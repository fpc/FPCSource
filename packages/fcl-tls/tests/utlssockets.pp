{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TTLSSocketHandler over a Unix socket pair, with the test client on the other end.
}
unit utlssockets;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, BaseUnix, Unix, Sockets, ssockets, sslbase, sslsockets, fphashutils,
  fppem, FpTls.Consts, FpTls.Server, FpTls.Sockets, utlstestclient, utlscredentials;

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
    procedure TestConnectRaises;
    procedure TestUpdateKeys;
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


procedure TTestTLSSocketHandler.TestConnectRaises;

begin
  try
    FHandler.Connect;
    Fail('Connect raises');
  except
    on E: ESSLSocketError do ;
  end;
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


initialization
  RegisterTest(TTestTLSSocketHandler);
end.
