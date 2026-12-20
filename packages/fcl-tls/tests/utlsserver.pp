{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 server handshakes, application data, key updates and error handling against the test client.
}
unit utlsserver;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, fpecc, fpmlkem, FpTls.Consts, FpTls.Types, FpTls.Buffers,
  FpTls.RecordLayer, FpTls.Server,
  utlstestclient;

type

  { TTestTLSServer }

  TTestTLSServer = class(TTestCase)
  private
    FCredentials: TTestECDSACredentials;
    FConfig: TTLSServerConfig;
    FServer: TTLSServerConnection;
    FClient: TTestTLSClient;
    procedure Connect;
    procedure ExpectAlert(aAlert: Byte; const aMessage: String);
    procedure FeedRecord(aType: Byte; const aBody: TBytes);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestHandshakeAES128;
    procedure TestHandshakeChaChaPreferred;
    procedure TestHandshakeAES256;
    procedure TestHandshakeP256;
    procedure TestHandshakeP384;
    procedure TestHandshakeRSA;
    procedure TestCertificateChain;
    procedure TestHelloRetryRequest;
    procedure TestHelloRetryP384;
    procedure TestHelloRetryCompatibilityMode;
    procedure TestCompatibilityCCS;
    procedure TestALPN;
    procedure TestALPNServerPreference;
    procedure TestALPNNoOverlap;
    procedure TestALPNIgnoredWithoutServerList;
    procedure TestServerName;
    procedure TestApplicationData;
    procedure TestByteByByte;
    procedure TestFragmentedClientHello;
    procedure TestKeyUpdateRequested;
    procedure TestKeyUpdateLimit;
    procedure TestUpdateKeys;
    procedure TestEarlyDataSkipped;
    procedure TestCloseNotify;
    procedure TestPeerFatalAlert;
    procedure TestWriteBeforeConnected;
    procedure TestNoSharedCipherSuite;
    procedure TestNoSharedGroup;
    procedure TestKeyShareNotInGroups;
    procedure TestHelloRetryChanged;
    procedure TestHelloRetryReordered;
    procedure TestHelloRetryReorderedStrict;
    procedure TestEmptyKeyShare;
    procedure TestNoSharedSignatureScheme;
    procedure TestNoSupportedVersions;
    procedure TestSSL3LegacyVersion;
    procedure TestMissingSignatureAlgorithms;
    procedure TestMissingKeyShare;
    procedure TestDuplicateExtension;
    procedure TestSmallOrderKeyShare;
    procedure TestInvalidP256KeyShare;
    procedure TestInvalidP384KeyShare;
    procedure TestP384KeyShareSize;
    procedure TestHybridKeyShareSize;
    procedure TestHybridKeyShareModulus;
    procedure TestHybridZeroX25519;
    procedure TestHybridHandshake;
    procedure TestHybridPreferred;
    procedure TestHelloRetryHybrid;
    procedure TestHybridWithoutShare;
    procedure TestTruncatedClientHello;
    procedure TestRecordOverflow;
    procedure TestPlaintextRecordOverflow;
    procedure TestUnknownContentType;
    procedure TestPlainHTTPRequest;
    procedure TestEncryptedRecordFirst;
    procedure TestInvalidCCS;
    procedure TestBadClientFinished;
    procedure TestPostHandshakeMessage;
    procedure TestEmptyAlert;
    procedure TestDataAfterClientHello;
    procedure TestInputAfterFailure;
  end;

implementation

const
  TestChain: array[0..1] of String = ('3003020101', '30050203010001');


// Raw extension of type aType with body aBody.
function Extension(aType: Word; const aBody: TBytes): TBytes;

begin
  Result:=Concat([Hi(aType),Lo(aType),Hi(Length(aBody)),Lo(Length(aBody))],aBody);
end;


// aCount bytes counting up from aStart.
function Pattern(aCount: Integer; aStart: Byte = 0): TBytes;

var
  I: Integer;

begin
  Result:=nil;
  SetLength(Result,aCount);
  for I:=0 to aCount-1 do
    Result[I]:=Byte(aStart+I);
end;


procedure TTestTLSServer.SetUp;

begin
  FCredentials:=TTestECDSACredentials.Create([HexStrToBytes(TestChain[0]),HexStrToBytes(TestChain[1])]);
  FConfig:=TTLSServerConfig.Create;
  FConfig.Credentials:=FCredentials;
  FServer:=TTLSServerConnection.Create(FConfig);
  FClient:=TTestTLSClient.Create;
end;


procedure TTestTLSServer.TearDown;

begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
  FreeAndNil(FConfig);
  FreeAndNil(FCredentials);
end;


procedure TTestTLSServer.Connect;

begin
  FClient.Start;
  TLSExchange(FClient,FServer);
  AssertEquals('Server error','',FServer.ErrorMessage);
  AssertTrue('Client verified the server Finished',FClient.ServerFinishedOK);
  AssertTrue('Client connected',FClient.Connected);
  AssertTrue('Server connected',FServer.State=tcsConnected);
end;


procedure TTestTLSServer.ExpectAlert(aAlert: Byte; const aMessage: String);

begin
  AssertTrue(aMessage+': failed state',FServer.State=tcsFailed);
  AssertEquals(aMessage+': alert sent ('+FServer.ErrorMessage+')',TLSAlertName(aAlert),TLSAlertName(FServer.AlertSent));
end;


procedure TTestTLSServer.FeedRecord(aType: Byte; const aBody: TBytes);

var
  lQueue: TTLSByteQueue;

begin
  lQueue:=TTLSByteQueue.Create;
  try
    TLSWritePlainRecord(aType,PByte(aBody),Length(aBody),lQueue);
    FServer.Feed(lQueue.TakeAll);
  finally
    lQueue.Free;
  end;
end;


procedure TTestTLSServer.TestHandshakeAES128;

begin
  FClient.CipherSuites:=[TLS_AES_128_GCM_SHA256];
  Connect;
  AssertTrue('Server suite',FServer.CipherSuite=tcsAES128GCMSHA256);
  AssertTrue('Client suite',FClient.Suite=tcsAES128GCMSHA256);
  AssertTrue('x25519',FServer.Group=tgX25519);
  AssertFalse('No HelloRetryRequest',FClient.HelloRetry);
  AssertEquals('Signature scheme',TLSSigEcdsaSecp256r1Sha256,FClient.VerifyScheme);
  AssertTrue('CertificateVerify signature valid',
    VerifyECDSA(FCredentials.PublicKey,FClient.VerifyContent,FClient.VerifySignature));
end;


procedure TTestTLSServer.TestHandshakeChaChaPreferred;

begin
  Connect;
  AssertTrue('ChaCha20-Poly1305 preferred over the client order',FServer.CipherSuite=tcsChaCha20Poly1305SHA256);
  AssertTrue('Client suite',FClient.Suite=tcsChaCha20Poly1305SHA256);
end;


procedure TTestTLSServer.TestHandshakeAES256;

begin
  FConfig.CipherSuites:=[tcsAES256GCMSHA384];
  Connect;
  AssertTrue('AES-256-GCM-SHA384',FServer.CipherSuite=tcsAES256GCMSHA384);
  FClient.SendAppData(Pattern(100));
  TLSExchange(FClient,FServer);
  AssertEquals('Data with SHA-384 keys',100,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHandshakeP256;

begin
  FClient.Groups:=[TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[TLSGroupSecp256r1];
  Connect;
  AssertTrue('secp256r1',FServer.Group=tgSecp256r1);
  AssertEquals('Client saw secp256r1',TLSGroupSecp256r1,FClient.SelectedGroup);
end;


procedure TTestTLSServer.TestHandshakeP384;

begin
  FClient.Groups:=[TLSGroupSecp384r1];
  FClient.KeyShareGroups:=[TLSGroupSecp384r1];
  Connect;
  AssertTrue('secp384r1',FServer.Group=tgSecp384r1);
  AssertEquals('Client saw secp384r1',TLSGroupSecp384r1,FClient.SelectedGroup);
  FClient.SendAppData(Pattern(100));
  TLSExchange(FClient,FServer);
  AssertEquals('Data with secp384r1 keys',100,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHandshakeRSA;

var
  lCredentials: TTestRSACredentials;

begin
  lCredentials:=TTestRSACredentials.Create([HexStrToBytes(TestChain[0])]);
  try
    FConfig.Credentials:=lCredentials;
    Connect;
    AssertEquals('Signature scheme',TLSSigRsaPssRsaeSha256,FClient.VerifyScheme);
    AssertTrue('RSA-PSS CertificateVerify valid',VerifyRSAPSS(FClient.VerifyContent,FClient.VerifySignature));
  finally
    FreeAndNil(FServer);
    lCredentials.Free;
  end;
end;


procedure TTestTLSServer.TestCertificateChain;

begin
  Connect;
  AssertEquals('Certificates sent',2,Length(FClient.Certificates));
  AssertEquals('Server certificate',TestChain[0],LowerCase(BytesToHexStr(FClient.Certificates[0])));
  AssertEquals('Intermediate certificate',TestChain[1],LowerCase(BytesToHexStr(FClient.Certificates[1])));
end;


procedure TTestTLSServer.TestHelloRetryRequest;

begin
  FClient.Groups:=[$0019,TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[$0019];
  Connect;
  AssertTrue('HelloRetryRequest sent',FClient.HelloRetry);
  AssertTrue('secp256r1 requested',FServer.Group=tgSecp256r1);
  FClient.SendAppData(Pattern(10));
  TLSExchange(FClient,FServer);
  AssertEquals('Data after a retry',10,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHelloRetryP384;

begin
  FClient.Groups:=[$0019,TLSGroupSecp384r1];
  FClient.KeyShareGroups:=[$0019];
  Connect;
  AssertTrue('HelloRetryRequest sent',FClient.HelloRetry);
  AssertTrue('secp384r1 requested',FServer.Group=tgSecp384r1);
  AssertEquals('Client saw secp384r1',TLSGroupSecp384r1,FClient.SelectedGroup);
  FClient.SendAppData(Pattern(10));
  TLSExchange(FClient,FServer);
  AssertEquals('Data after a retry to secp384r1',10,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHelloRetryCompatibilityMode;

var
  lOutput: String;

begin
  FClient.SessionID:=Pattern(32,$40);
  FClient.Groups:=[$0019,TLSGroupX25519];
  FClient.KeyShareGroups:=[$0019];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  lOutput:=LowerCase(BytesToHexStr(FServer.TakeOutput));
  AssertEquals('HelloRetryRequest followed by one change_cipher_spec','140303000101',Copy(lOutput,Length(lOutput)-11,12));
  AssertTrue('Session ID echoed',Pos(LowerCase(BytesToHexStr(Pattern(32,$40))),lOutput)>0);
  FClient.Feed(HexStrToBytes(lOutput));
  FServer.Feed(FClient.TakeOutput);
  lOutput:=LowerCase(BytesToHexStr(FServer.TakeOutput));
  AssertEquals('No second change_cipher_spec',0,Pos('140303000101',lOutput));
  FClient.Feed(HexStrToBytes(lOutput));
  TLSExchange(FClient,FServer);
  AssertTrue('Connected',FServer.State=tcsConnected);
end;


procedure TTestTLSServer.TestCompatibilityCCS;

var
  lOutput: String;

begin
  FClient.SessionID:=Pattern(32);
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  lOutput:=LowerCase(BytesToHexStr(FServer.TakeOutput));
  AssertTrue('change_cipher_spec after ServerHello',Pos('140303000101',lOutput)>0);
  FClient.Feed(HexStrToBytes(lOutput));
  TLSExchange(FClient,FServer);
  AssertTrue('Connected with the client change_cipher_spec',FServer.State=tcsConnected);
end;


procedure TTestTLSServer.TestALPN;

begin
  FConfig.ALPNProtocols:=['h2','http/1.1'];
  FClient.ALPNProtocols:=['http/1.1'];
  Connect;
  AssertEquals('Server selection','http/1.1',FServer.ALPNProtocol);
  AssertEquals('Client received','http/1.1',FClient.ServerALPN);
end;


procedure TTestTLSServer.TestALPNServerPreference;

begin
  FConfig.ALPNProtocols:=['h2','http/1.1'];
  FClient.ALPNProtocols:=['http/1.1','h2'];
  Connect;
  AssertEquals('Server preference','h2',FServer.ALPNProtocol);
end;


procedure TTestTLSServer.TestALPNNoOverlap;

begin
  FConfig.ALPNProtocols:=['h2'];
  FClient.ALPNProtocols:=['spdy/3'];
  FClient.Start;
  TLSExchange(FClient,FServer);
  ExpectAlert(TLSAlertNoApplicationProtocol,'No shared protocol');
  AssertEquals('Client received the alert',TLSAlertNoApplicationProtocol,FClient.ServerAlert);
end;


procedure TTestTLSServer.TestALPNIgnoredWithoutServerList;

begin
  FClient.ALPNProtocols:=['h2'];
  Connect;
  AssertEquals('No protocol selected','',FServer.ALPNProtocol);
  AssertEquals('No ALPN extension','',FClient.ServerALPN);
end;


procedure TTestTLSServer.TestServerName;

begin
  FClient.ServerName:='www.example.org';
  Connect;
  AssertEquals('Server name','www.example.org',FServer.ServerName);
  AssertTrue('server_name acknowledged',FClient.ServerNameAck);
end;


procedure TTestTLSServer.TestApplicationData;

var
  lData, lRead: TBytes;

begin
  Connect;
  lData:=Pattern(40000,3);
  FClient.SendAppData(Copy(lData,0,TLSMaxPlaintext));
  FClient.SendAppData(Copy(lData,TLSMaxPlaintext,MaxInt));
  TLSExchange(FClient,FServer);
  AssertEquals('Server received all',Length(lData),FServer.ApplicationDataAvailable);
  SetLength(lRead,Length(lData));
  AssertEquals('Read',Length(lData),FServer.ReadApplicationData(PByte(lRead),Length(lRead)));
  AssertTrue('Same bytes',CompareMem(@lData[0],@lRead[0],Length(lData)));
  FServer.WriteApplicationData(lData);
  TLSExchange(FClient,FServer);
  lRead:=FClient.TakeAppData;
  AssertEquals('Client received all',Length(lData),Length(lRead));
  AssertTrue('Client bytes',CompareMem(@lData[0],@lRead[0],Length(lData)));
end;


procedure TTestTLSServer.TestByteByByte;

var
  lData: TBytes;
  I: Integer;

begin
  FClient.Start;
  lData:=FClient.TakeOutput;
  for I:=0 to Length(lData)-1 do
    FServer.Feed(@lData[I],1);
  FClient.Feed(FServer.TakeOutput);
  lData:=FClient.TakeOutput;
  for I:=0 to Length(lData)-1 do
    FServer.Feed(@lData[I],1);
  AssertTrue('Connected one byte at a time',FServer.State=tcsConnected);
end;


procedure TTestTLSServer.TestFragmentedClientHello;

var
  lHello: TBytes;

begin
  FClient.Start;
  FClient.TakeOutput;
  lHello:=FClient.ClientHello;
  FeedRecord(TLSContentHandshake,Copy(lHello,0,3));
  FeedRecord(TLSContentHandshake,Copy(lHello,3,50));
  FeedRecord(TLSContentHandshake,Copy(lHello,53,MaxInt));
  FClient.Feed(FServer.TakeOutput);
  TLSExchange(FClient,FServer);
  AssertTrue('ClientHello over three records',FServer.State=tcsConnected);
end;


procedure TTestTLSServer.TestKeyUpdateRequested;

begin
  Connect;
  FClient.SendKeyUpdate(1);
  FClient.SendAppData(Pattern(20));
  TLSExchange(FClient,FServer);
  AssertEquals('Server answered with a KeyUpdate',1,FClient.KeyUpdatesReceived);
  AssertEquals('Data under the new client key',20,FServer.ApplicationDataAvailable);
  FServer.WriteApplicationData(Pattern(30));
  TLSExchange(FClient,FServer);
  AssertEquals('Data under the new server key',30,Length(FClient.TakeAppData));
  FClient.SendKeyUpdate(0);
  TLSExchange(FClient,FServer);
  AssertEquals('No answer to update_not_requested',1,FClient.KeyUpdatesReceived);
  FClient.SendProtected(TLSContentHandshake,TBytes.Create(TLSHandshakeKeyUpdate,0,0,1,2));
  TLSExchange(FClient,FServer);
  ExpectAlert(TLSAlertIllegalParameter,'Invalid KeyUpdate value');
end;


procedure TTestTLSServer.TestKeyUpdateLimit;

var
  I: Integer;

begin
  Connect;
  FServer.KeyUpdateLimit:=2;
  for I:=1 to 5 do
    FServer.WriteApplicationData(Pattern(10,I));
  TLSExchange(FClient,FServer);
  AssertEquals('KeyUpdates sent',2,FClient.KeyUpdatesReceived);
  AssertEquals('All data received',50,Length(FClient.TakeAppData));
end;


procedure TTestTLSServer.TestUpdateKeys;

begin
  try
    FServer.UpdateKeys;
    Fail('UpdateKeys before the handshake raises ETLSError');
  except
    on E: ETLSError do ;
  end;
  Connect;
  FServer.UpdateKeys;
  FServer.WriteApplicationData(Pattern(25));
  TLSExchange(FClient,FServer);
  AssertEquals('KeyUpdate received',1,FClient.KeyUpdatesReceived);
  AssertEquals('Data under the new server key',25,Length(FClient.TakeAppData));
  FServer.UpdateKeys(True);
  TLSExchange(FClient,FServer);
  AssertEquals('Second KeyUpdate received',2,FClient.KeyUpdatesReceived);
  FClient.SendAppData(Pattern(15));
  TLSExchange(FClient,FServer);
  AssertEquals('Data under the client key updated on request',15,FServer.ApplicationDataAvailable);
  AssertEquals('No answer to the client KeyUpdate',2,FClient.KeyUpdatesReceived);
  FServer.WriteApplicationData(Pattern(5));
  TLSExchange(FClient,FServer);
  AssertEquals('Server data after the exchange',5,Length(FClient.TakeAppData));
  FServer.Close;
  try
    FServer.UpdateKeys;
    Fail('UpdateKeys after Close raises ETLSError');
  except
    on E: ETLSError do ;
  end;
end;


procedure TTestTLSServer.TestEarlyDataSkipped;

begin
  FClient.EarlyData:=True;
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  FServer.Feed(HexStrToBytes('1703030020'+LowerCase(BytesToHexStr(Pattern(32)))));
  AssertEquals('0-RTT record skipped','',FServer.ErrorMessage);
  FClient.Feed(FServer.TakeOutput);
  TLSExchange(FClient,FServer);
  AssertTrue('Connected',FServer.State=tcsConnected);
  FServer.Feed(HexStrToBytes('1703030020'+LowerCase(BytesToHexStr(Pattern(32)))));
  ExpectAlert(TLSAlertBadRecordMac,'No skipping after the handshake');
end;


procedure TTestTLSServer.TestCloseNotify;

begin
  Connect;
  FServer.Close;
  TLSExchange(FClient,FServer);
  AssertEquals('Client received close_notify',TLSAlertCloseNotify,FClient.ServerAlert);
  AssertTrue('Server closed',FServer.State=tcsClosed);
  try
    FServer.WriteApplicationData(Pattern(1));
    Fail('Writing after Close raises ETLSError');
  except
    on E: ETLSError do ;
  end;
  FClient.SendAlert(TLSAlertLevelWarning,TLSAlertCloseNotify);
  TLSExchange(FClient,FServer);
  AssertTrue('Peer closed',FServer.PeerClosed);
end;


procedure TTestTLSServer.TestPeerFatalAlert;

begin
  Connect;
  FClient.SendAlert(TLSAlertLevelFatal,TLSAlertBadCertificate);
  TLSExchange(FClient,FServer);
  AssertTrue('Failed',FServer.State=tcsFailed);
  AssertEquals('Peer alert',TLSAlertBadCertificate,FServer.PeerAlert);
  AssertEquals('No alert sent back',-1,FServer.AlertSent);
end;


procedure TTestTLSServer.TestWriteBeforeConnected;

begin
  try
    FServer.WriteApplicationData(Pattern(1));
    Fail('Writing before the handshake raises ETLSError');
  except
    on E: ETLSError do ;
  end;
end;


procedure TTestTLSServer.TestNoSharedCipherSuite;

begin
  FConfig.CipherSuites:=[tcsAES256GCMSHA384];
  FClient.CipherSuites:=[TLS_AES_128_GCM_SHA256];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertHandshakeFailure,'No shared suite');
  AssertEquals('Plaintext fatal alert','15030300020228',LowerCase(BytesToHexStr(FServer.TakeOutput)));
end;


procedure TTestTLSServer.TestNoSharedGroup;

begin
  FClient.Groups:=[$0019];
  FClient.KeyShareGroups:=[$0019];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertHandshakeFailure,'No shared group');
end;


procedure TTestTLSServer.TestKeyShareNotInGroups;

begin
  FClient.Groups:=[TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[TLSGroupX25519];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'Key share for a group missing from supported_groups');
end;


procedure TTestTLSServer.TestHelloRetryChanged;

begin
  FClient.Groups:=[$0019,TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[$0019];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  FClient.ServerName:='changed.example';
  FClient.Feed(FServer.TakeOutput);
  AssertTrue('HelloRetryRequest sent',FClient.HelloRetry);
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'server_name added in the second ClientHello');
end;


procedure TTestTLSServer.TestHelloRetryReordered;

begin
  FClient.Groups:=[$0019,TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[$0019];
  FClient.ExtraExtensions:=Concat(Extension($5A5A,TBytes.Create(1)),Extension($6B6B,TBytes.Create(2)));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  FClient.ExtraExtensions:=Concat(Extension($6B6B,TBytes.Create(2)),Extension($5A5A,TBytes.Create(1)));
  FClient.Feed(FServer.TakeOutput);
  AssertTrue('HelloRetryRequest sent',FClient.HelloRetry);
  TLSExchange(FClient,FServer);
  AssertTrue('Reordered second ClientHello accepted',FServer.State=tcsConnected);
end;


procedure TTestTLSServer.TestHelloRetryReorderedStrict;

begin
  FConfig.StrictRetryOrder:=True;
  FClient.Groups:=[$0019,TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[$0019];
  FClient.ExtraExtensions:=Concat(Extension($5A5A,TBytes.Create(1)),Extension($6B6B,TBytes.Create(2)));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  FClient.ExtraExtensions:=Concat(Extension($6B6B,TBytes.Create(2)),Extension($5A5A,TBytes.Create(1)));
  FClient.Feed(FServer.TakeOutput);
  AssertTrue('HelloRetryRequest sent',FClient.HelloRetry);
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'Extensions reordered in the second ClientHello');
end;


procedure TTestTLSServer.TestEmptyKeyShare;

begin
  FClient.SkipExtensions:=[TLSExtKeyShare];
  FClient.ExtraExtensions:=Extension(TLSExtKeyShare,TBytes.Create(0,4,0,$1D,0,0));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'Empty x25519 key share');
end;


procedure TTestTLSServer.TestNoSharedSignatureScheme;

begin
  FClient.SignatureSchemes:=[TLSSigRsaPssRsaeSha256];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertHandshakeFailure,'No shared signature scheme');
end;


procedure TTestTLSServer.TestNoSupportedVersions;

begin
  FClient.SkipExtensions:=[TLSExtSupportedVersions];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertProtocolVersion,'TLS 1.2 client');
end;


procedure TTestTLSServer.TestSSL3LegacyVersion;

var
  lHello: TBytes;

begin
  FClient.Start;
  lHello:=FClient.TakeOutput;
  // legacy_version follows the record header and the handshake header.
  lHello[TLSRecordHeaderSize+4]:=3;
  lHello[TLSRecordHeaderSize+5]:=0;
  FServer.Feed(lHello);
  ExpectAlert(TLSAlertProtocolVersion,'legacy_version SSL 3.0 with supported_versions TLS 1.3');
end;


procedure TTestTLSServer.TestMissingSignatureAlgorithms;

begin
  FClient.SkipExtensions:=[TLSExtSignatureAlgorithms];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertMissingExtension,'No signature_algorithms');
end;


procedure TTestTLSServer.TestMissingKeyShare;

begin
  FClient.SkipExtensions:=[TLSExtKeyShare];
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertMissingExtension,'No key_share');
end;


procedure TTestTLSServer.TestDuplicateExtension;

begin
  FClient.ExtraExtensions:=Extension(TLSExtSupportedVersions,TBytes.Create(2,3,4));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'Duplicate supported_versions');
end;


procedure TTestTLSServer.TestSmallOrderKeyShare;

begin
  SetLength(FClient.KeyShareOverride,32);
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'All-zero x25519 share');
end;


procedure TTestTLSServer.TestInvalidP256KeyShare;

begin
  FClient.Groups:=[TLSGroupSecp256r1];
  FClient.KeyShareGroups:=[TLSGroupSecp256r1];
  FClient.KeyShareOverride:=Concat([4],Pattern(64,1));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'Point not on the curve');
end;


procedure TTestTLSServer.TestInvalidP384KeyShare;

begin
  FClient.Groups:=[TLSGroupSecp384r1];
  FClient.KeyShareGroups:=[TLSGroupSecp384r1];
  FClient.KeyShareOverride:=Concat([4],Pattern(96,1));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'P-384 point not on the curve');
end;


procedure TTestTLSServer.TestP384KeyShareSize;

begin
  FClient.Groups:=[TLSGroupSecp384r1];
  FClient.KeyShareGroups:=[TLSGroupSecp384r1];
  FClient.KeyShareOverride:=Concat([4],Pattern(64,1));
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'P-256 sized share for secp384r1');
end;


procedure TTestTLSServer.TestHybridKeyShareSize;

var
  lEncapsKey, lDecapsKey: TBytes;

begin
  TMLKem768.GenerateKeyPair(lEncapsKey,lDecapsKey);
  FClient.Groups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareGroups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareOverride:=lEncapsKey;
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'X25519MLKEM768 share without the x25519 part');
end;


procedure TTestTLSServer.TestHybridKeyShareModulus;

var
  lShare: TBytes;

begin
  lShare:=nil;
  SetLength(lShare,MLKem768EncapsKeySize+32);
  FillChar(lShare[0],Length(lShare),$FF);
  FClient.Groups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareGroups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareOverride:=lShare;
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'Encapsulation key with coefficients of 4095');
end;


procedure TTestTLSServer.TestHybridZeroX25519;

var
  lEncapsKey, lDecapsKey, lShare: TBytes;

begin
  TMLKem768.GenerateKeyPair(lEncapsKey,lDecapsKey);
  lShare:=nil;
  SetLength(lShare,32);
  FClient.Groups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareGroups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareOverride:=Concat(lEncapsKey,lShare);
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertIllegalParameter,'X25519MLKEM768 share with an all-zero x25519 part');
end;


procedure TTestTLSServer.TestHybridHandshake;

begin
  FClient.Groups:=[TLSGroupX25519MLKEM768];
  FClient.KeyShareGroups:=[TLSGroupX25519MLKEM768];
  Connect;
  AssertFalse('No HelloRetryRequest',FClient.HelloRetry);
  AssertTrue('X25519MLKEM768 selected',FServer.Group=tgX25519MLKEM768);
  AssertEquals('Client saw X25519MLKEM768',TLSGroupX25519MLKEM768,FClient.SelectedGroup);
  FClient.SendAppData(Pattern(10));
  TLSExchange(FClient,FServer);
  AssertEquals('Data with X25519MLKEM768',10,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHybridPreferred;

begin
  FClient.Groups:=[TLSGroupX25519,TLSGroupX25519MLKEM768];
  FClient.KeyShareGroups:=[TLSGroupX25519,TLSGroupX25519MLKEM768];
  Connect;
  AssertTrue('X25519MLKEM768 preferred over an earlier x25519 share',FServer.Group=tgX25519MLKEM768);
  FClient.SendAppData(Pattern(10));
  TLSExchange(FClient,FServer);
  AssertEquals('Data after choosing from two shares',10,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHelloRetryHybrid;

begin
  FClient.Groups:=[$0019,TLSGroupX25519MLKEM768];
  FClient.KeyShareGroups:=[$0019];
  Connect;
  AssertTrue('HelloRetryRequest sent',FClient.HelloRetry);
  AssertTrue('X25519MLKEM768 requested',FServer.Group=tgX25519MLKEM768);
  FClient.SendAppData(Pattern(10));
  TLSExchange(FClient,FServer);
  AssertEquals('Data after a retry to X25519MLKEM768',10,FServer.ApplicationDataAvailable);
end;


procedure TTestTLSServer.TestHybridWithoutShare;

begin
  FClient.Groups:=[TLSGroupX25519MLKEM768,TLSGroupX25519];
  FClient.KeyShareGroups:=[TLSGroupX25519];
  Connect;
  AssertFalse('No HelloRetryRequest when an x25519 share is present',FClient.HelloRetry);
  AssertTrue('x25519 share used',FServer.Group=tgX25519);
end;



procedure TTestTLSServer.TestTruncatedClientHello;

var
  lHello: TBytes;
  lLen: Integer;

begin
  FClient.Start;
  FClient.TakeOutput;
  lHello:=Copy(FClient.ClientHello,0,Length(FClient.ClientHello)-1);
  lLen:=Length(lHello)-4;
  lHello[1]:=Byte(lLen shr 16);
  lHello[2]:=Byte(lLen shr 8);
  lHello[3]:=Byte(lLen);
  FeedRecord(TLSContentHandshake,lHello);
  ExpectAlert(TLSAlertDecodeError,'Extension past the message end');
end;


procedure TTestTLSServer.TestRecordOverflow;

begin
  FServer.Feed(HexStrToBytes('1603034101'));
  ExpectAlert(TLSAlertRecordOverflow,'Record longer than 2^14+256');
end;


procedure TTestTLSServer.TestPlaintextRecordOverflow;

begin
  FServer.Feed(HexStrToBytes('1603034001'));
  ExpectAlert(TLSAlertRecordOverflow,'Unprotected record longer than 2^14');
end;


procedure TTestTLSServer.TestUnknownContentType;

begin
  FServer.Feed(HexStrToBytes('63030300020000'));
  ExpectAlert(TLSAlertUnexpectedMessage,'Content type 99');
end;


procedure TTestTLSServer.TestPlainHTTPRequest;

begin
  FServer.Feed(PByte(PAnsiChar('GET /')),5);
  ExpectAlert(TLSAlertUnexpectedMessage,'HTTP request rejected from the record header');
end;


procedure TTestTLSServer.TestEncryptedRecordFirst;

begin
  FServer.Feed(HexStrToBytes('17030300020000'));
  ExpectAlert(TLSAlertUnexpectedMessage,'Application data before ClientHello');
end;


procedure TTestTLSServer.TestInvalidCCS;

begin
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  FServer.Feed(HexStrToBytes('140303000102'));
  ExpectAlert(TLSAlertUnexpectedMessage,'change_cipher_spec value 2');
end;


procedure TTestTLSServer.TestBadClientFinished;

begin
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  FClient.Feed(FServer.TakeOutput);
  FClient.TakeOutput;
  FClient.WriteCipher.SetSecret(FServer.CipherSuite,Pattern(32));
  FClient.SendProtected(TLSContentHandshake,Concat([TLSHandshakeFinished,0,0,32],Pattern(32)));
  FServer.Feed(FClient.TakeOutput);
  ExpectAlert(TLSAlertBadRecordMac,'Finished under a wrong key');
end;


procedure TTestTLSServer.TestPostHandshakeMessage;

begin
  Connect;
  FClient.SendProtected(TLSContentHandshake,TBytes.Create(TLSHandshakeNewSessionTicket,0,0,0));
  TLSExchange(FClient,FServer);
  ExpectAlert(TLSAlertUnexpectedMessage,'NewSessionTicket from the client');
  AssertEquals('Client received the encrypted alert',TLSAlertUnexpectedMessage,FClient.ServerAlert);
end;


procedure TTestTLSServer.TestEmptyAlert;

begin
  Connect;
  FClient.SendProtected(TLSContentAlert,nil);
  TLSExchange(FClient,FServer);
  ExpectAlert(TLSAlertUnexpectedMessage,'Protected alert record without content');
end;


procedure TTestTLSServer.TestDataAfterClientHello;

begin
  FClient.Start;
  FClient.TakeOutput;
  FeedRecord(TLSContentHandshake,Concat(FClient.ClientHello,TBytes.Create(TLSHandshakeFinished,0)));
  ExpectAlert(TLSAlertUnexpectedMessage,'Handshake data in the ClientHello record after the message');
end;


procedure TTestTLSServer.TestInputAfterFailure;

begin
  FServer.Feed(HexStrToBytes('63030300020000'));
  FServer.TakeOutput;
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  AssertEquals('Nothing sent after a failure',0,FServer.OutputPending);
end;


initialization
  RegisterTest(TTestTLSServer);
end.
