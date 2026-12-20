{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 handshakes in QUIC mode (RFC 9001): handshake data per encryption level and traffic secrets.
}
unit utlsquic;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphashutils, FpTls.Consts, FpTls.Types, FpTls.Connection,
  FpTls.Server, FpTls.Client, FpTls.Credentials, utlscredentials;

type
  TTLSQuicItems = array of TTLSQuicItem;

  // QUIC mode of TTLSClientConnection and TTLSServerConnection.
  TTestTLSQuic = class(TTestCase)
  private
    FCredentials: TTLSKeyCredentials;
    FServerConfig: TTLSServerConfig;
    FClientConfig: TTLSClientConfig;
    FServer: TTLSServerConnection;
    FClient: TTLSClientConnection;
    FServerItems: TTLSQuicItems;
    FClientItems: TTLSQuicItems;
    procedure CreatePair(aQuicServer: Boolean = True; aQuicClient: Boolean = True);
    function Transfer(aFrom, aTo: TTLSConnection; var aLog: TTLSQuicItems): Boolean;
    procedure Exchange;
    function FindItem(const aLog: TTLSQuicItems; aKind: TTLSQuicItemKind; aLevel: TTLSQuicLevel): TBytes;
    function DataLevels(const aLog: TTLSQuicItems): String;
    procedure CheckConnected;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestHandshake;
    procedure TestHelloRetry;
    procedure TestByteByByte;
    procedure TestCompatibilityModeIgnored;
    procedure TestRecordsRefused;
    procedure TestNotQuic;
    procedure TestEnableAfterStart;
    procedure TestWrongLevel;
    procedure TestDataAfterKeyChange;
    procedure TestKeyUpdateRefused;
    procedure TestMissingTransportParams;
    procedure TestALPNRequired;
  end;

implementation

const
  ClientParams: array[0..3] of Byte = ($04, $02, $BB, $BB);
  ServerParams: array[0..2] of Byte = ($04, $01, $AA);


// Bytes of aData.
function BytesOf(const aData: array of Byte): TBytes;

begin
  Result:=nil;
  SetLength(Result,Length(aData));
  if Length(aData)>0 then
    Move(aData[0],Result[0],Length(aData));
end;


procedure TTestTLSQuic.SetUp;

begin
  FServerConfig:=TTLSServerConfig.Create;
  FServerConfig.ALPNProtocols:=['h3'];
  FClientConfig:=TTLSClientConfig.Create;
  FClientConfig.VerifyPeer:=False;
  FClientConfig.ALPNProtocols:=['h3'];
  FCredentials:=TTLSKeyCredentials.Create;
  FCredentials.LoadCertificates(TextBytes(ECCert));
  FCredentials.LoadPrivateKey(TextBytes(ECKeyPKCS8));
  FServerConfig.Credentials:=FCredentials;
end;


procedure TTestTLSQuic.TearDown;

begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
  FreeAndNil(FClientConfig);
  FreeAndNil(FServerConfig);
  FreeAndNil(FCredentials);
  FServerItems:=nil;
  FClientItems:=nil;
end;


procedure TTestTLSQuic.CreatePair(aQuicServer: Boolean; aQuicClient: Boolean);

begin
  FServer:=TTLSServerConnection.Create(FServerConfig);
  FClient:=TTLSClientConnection.Create(FClientConfig,'server.example');
  if aQuicServer then
    FServer.EnableQuic(BytesOf(ServerParams));
  if aQuicClient then
    FClient.EnableQuic(BytesOf(ClientParams));
end;


function TTestTLSQuic.Transfer(aFrom, aTo: TTLSConnection; var aLog: TTLSQuicItems): Boolean;

var
  lItem: TTLSQuicItem;

begin
  Result:=False;
  while aFrom.TakeQuicItem(lItem) do
    begin
    Result:=True;
    SetLength(aLog,Length(aLog)+1);
    aLog[High(aLog)]:=lItem;
    if lItem.Kind=tqiData then
      aTo.FeedHandshake(lItem.Level,lItem.Data);
    end;
end;


procedure TTestTLSQuic.Exchange;

var
  lRounds: Integer;

begin
  lRounds:=0;
  while (Transfer(FClient,FServer,FClientItems) or Transfer(FServer,FClient,FServerItems)) and (lRounds<20) do
    Inc(lRounds);
end;


function TTestTLSQuic.FindItem(const aLog: TTLSQuicItems; aKind: TTLSQuicItemKind; aLevel: TTLSQuicLevel): TBytes;

var
  lItem: TTLSQuicItem;

begin
  Result:=nil;
  for lItem in aLog do
    if (lItem.Kind=aKind) and (lItem.Level=aLevel) then
      Exit(lItem.Data);
end;


function TTestTLSQuic.DataLevels(const aLog: TTLSQuicItems): String;

const
  Names: array[TTLSQuicItemKind] of String = ('D', 'R', 'W');

var
  lItem: TTLSQuicItem;

begin
  Result:='';
  for lItem in aLog do
    Result:=Result+Names[lItem.Kind]+IntToStr(Ord(lItem.Level));
end;


procedure TTestTLSQuic.CheckConnected;

var
  lLevel: TTLSQuicLevel;

begin
  AssertTrue('Client connected: '+FClient.ErrorMessage,FClient.State=tcsConnected);
  AssertTrue('Server connected: '+FServer.ErrorMessage,FServer.State=tcsConnected);
  AssertEquals('No client records',0,FClient.OutputPending);
  AssertEquals('No server records',0,FServer.OutputPending);
  AssertEquals('Client ALPN','h3',FClient.ALPNProtocol);
  AssertEquals('Server ALPN','h3',FServer.ALPNProtocol);
  AssertTrue('Server has client parameters',FServer.HasPeerTransportParameters);
  AssertTrue('Client has server parameters',FClient.HasPeerTransportParameters);
  AssertEquals('Client parameters','0402BBBB',BytesToHexStr(FServer.PeerTransportParameters));
  AssertEquals('Server parameters','0401AA',BytesToHexStr(FClient.PeerTransportParameters));
  for lLevel:=tqlHandshake to tqlApplication do
    begin
    AssertTrue('Client write secret',Length(FindItem(FClientItems,tqiWriteSecret,lLevel))>0);
    AssertEquals('Client write = server read',BytesToHexStr(FindItem(FClientItems,tqiWriteSecret,lLevel)),
      BytesToHexStr(FindItem(FServerItems,tqiReadSecret,lLevel)));
    AssertEquals('Server write = client read',BytesToHexStr(FindItem(FServerItems,tqiWriteSecret,lLevel)),
      BytesToHexStr(FindItem(FClientItems,tqiReadSecret,lLevel)));
    end;
end;


procedure TTestTLSQuic.TestHandshake;

begin
  CreatePair;
  AssertTrue('QUIC mode',FClient.QuicMode);
  FClient.Start;
  AssertEquals('No record output',0,FClient.OutputPending);
  Exchange;
  CheckConnected;
  AssertEquals('Client output: ClientHello, handshake keys, Finished, application keys','D0R1W1D1W2R2',
    DataLevels(FClientItems));
  AssertEquals('Server output: ServerHello, handshake key, flight, application key, client keys','D0W1D1W2R1R2',
    DataLevels(FServerItems));
end;


procedure TTestTLSQuic.TestHelloRetry;

begin
  FServerConfig.Groups:=[tgSecp384r1];
  CreatePair;
  FClient.Start;
  Exchange;
  CheckConnected;
  AssertTrue('HelloRetryRequest',FClient.HelloRetry);
  AssertEquals('Second ClientHello at Initial','D0D0R1W1D1W2R2',DataLevels(FClientItems));
  AssertEquals('HelloRetryRequest at Initial','D0D0W1D1W2R1R2',DataLevels(FServerItems));
end;


procedure TTestTLSQuic.TestByteByByte;

var
  lItem: TTLSQuicItem;
  lIndex: Integer;

begin
  CreatePair;
  FClient.Start;
  Transfer(FClient,FServer,FClientItems);
  while FServer.TakeQuicItem(lItem) do
    begin
    SetLength(FServerItems,Length(FServerItems)+1);
    FServerItems[High(FServerItems)]:=lItem;
    if lItem.Kind=tqiData then
      for lIndex:=0 to Length(lItem.Data)-1 do
        FClient.FeedHandshake(lItem.Level,@lItem.Data[lIndex],1);
    end;
  Exchange;
  CheckConnected;
end;


procedure TTestTLSQuic.TestCompatibilityModeIgnored;

var
  lItem: TTLSQuicItem;

begin
  AssertTrue('Compatibility mode configured',FClientConfig.CompatibilityMode);
  CreatePair;
  FClient.Start;
  AssertTrue('ClientHello',FClient.TakeQuicItem(lItem));
  AssertEquals('No legacy session ID',0,Length(TLSParseClientHello(lItem.Data).SessionID));
  AssertTrue('Transport parameters',TLSParseClientHello(lItem.Data).HasQuicParams);
end;


procedure TTestTLSQuic.TestRecordsRefused;

begin
  CreatePair;
  FServer.Feed(BytesOf([$16, $03, $01, $00, $00]));
  AssertTrue('Failed',FServer.State=tcsFailed);
  AssertEquals('internal_error',TLSAlertInternalError,FServer.AlertSent);
  AssertEquals('No alert record',0,FServer.OutputPending);
end;


procedure TTestTLSQuic.TestNotQuic;

begin
  CreatePair(False,False);
  FServer.FeedHandshake(tqlInitial,BytesOf([1, 0, 0, 0]));
  AssertTrue('Failed',FServer.State=tcsFailed);
  AssertEquals('internal_error',TLSAlertInternalError,FServer.AlertSent);
end;


procedure TTestTLSQuic.TestEnableAfterStart;

begin
  CreatePair(True,False);
  FClient.Start;
  try
    FClient.EnableQuic(BytesOf(ClientParams));
    Fail('EnableQuic after Start');
  except
    on E: ETLSError do
      AssertEquals('Message','QUIC mode enabled after the handshake started',E.Message);
  end;
end;


procedure TTestTLSQuic.TestWrongLevel;

var
  lItem: TTLSQuicItem;

begin
  CreatePair;
  FClient.Start;
  AssertTrue('ClientHello',FClient.TakeQuicItem(lItem));
  FServer.FeedHandshake(tqlHandshake,lItem.Data);
  AssertTrue('Failed',FServer.State=tcsFailed);
  AssertEquals('unexpected_message',TLSAlertUnexpectedMessage,FServer.AlertSent);
  AssertEquals('No output',False,FServer.TakeQuicItem(lItem));
end;


procedure TTestTLSQuic.TestDataAfterKeyChange;

var
  lItem: TTLSQuicItem;

begin
  CreatePair;
  FClient.Start;
  Transfer(FClient,FServer,FClientItems);
  AssertTrue('ServerHello',FServer.TakeQuicItem(lItem));
  AssertTrue('At Initial',lItem.Level=tqlInitial);
  FClient.FeedHandshake(tqlInitial,Concat(lItem.Data,BytesOf([TLSHandshakeEncryptedExtensions])));
  AssertTrue('Failed',FClient.State=tcsFailed);
  AssertEquals('unexpected_message',TLSAlertUnexpectedMessage,FClient.AlertSent);
end;


procedure TTestTLSQuic.TestKeyUpdateRefused;

begin
  CreatePair;
  FClient.Start;
  Exchange;
  CheckConnected;
  try
    FClient.UpdateKeys;
    Fail('UpdateKeys in QUIC mode');
  except
    on E: ETLSError do
      AssertEquals('UpdateKeys message','Not available in QUIC mode',E.Message);
  end;
  try
    FClient.WriteApplicationData(BytesOf([1]));
    Fail('WriteApplicationData in QUIC mode');
  except
    on E: ETLSError do
      AssertEquals('WriteApplicationData message','Not available in QUIC mode',E.Message);
  end;
  FClient.FeedHandshake(tqlApplication,BytesOf([TLSHandshakeKeyUpdate, 0, 0, 1, 0]));
  AssertTrue('Failed',FClient.State=tcsFailed);
  AssertEquals('unexpected_message',TLSAlertUnexpectedMessage,FClient.AlertSent);
end;


procedure TTestTLSQuic.TestMissingTransportParams;

var
  lRecord: TBytes;

begin
  FClientConfig.CompatibilityMode:=False;
  CreatePair(True,False);
  FClient.Start;
  lRecord:=FClient.TakeOutput;
  FServer.FeedHandshake(tqlInitial,Copy(lRecord,TLSRecordHeaderSize,Length(lRecord)-TLSRecordHeaderSize));
  AssertTrue('Failed',FServer.State=tcsFailed);
  AssertEquals('missing_extension',TLSAlertMissingExtension,FServer.AlertSent);
end;


procedure TTestTLSQuic.TestALPNRequired;

begin
  FClientConfig.ALPNProtocols:=nil;
  CreatePair;
  FClient.Start;
  Exchange;
  AssertTrue('Server failed',FServer.State=tcsFailed);
  AssertEquals('no_application_protocol',TLSAlertNoApplicationProtocol,FServer.AlertSent);
end;


initialization
  RegisterTest(TTestTLSQuic);
end.
