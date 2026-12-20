{
  This file is part of the Free Component Library.
  Tests for the TLS backend registry, and for connections and endpoints using the GnuTLS and native backends.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit utquicbackends;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, FpQuic.Consts, FpQuic.Buffers, FpQuic.Crypto, FpQuic.TLS,
  FpQuic.Connection, FpQuic.Endpoint, FpQuic.Native, FpTls.Types, utquichelpers, utquicnetwork;

type
  // Backend whose library never loads.
  TUnavailableBackend = class(TQuicTLSBackend)
  protected
    function DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext; override;
  public
    // Returns Unavailable.
    function Name: String; override;
    // Returns False.
    function Load: Boolean; override;
    // Returns nil.
    function CipherFactory: IQuicCipherFactory; override;
  end;

  // Backend registry tests, and GnuTLS and native connections and endpoints, also against OpenSSL.
  TTestQuicBackends = class(TTestCase)
  private
    FNet: TTestNetwork;
    function ServerTLS: TQuicTLSConfig;
    function ClientTLS: TQuicTLSConfig;
    procedure Echo(aClientBackend, aServerBackend: TQuicTLSBackend; aSize: Integer);
    procedure NetworkExchange(aClientBackend, aServerBackend: TQuicTLSBackend);
    procedure RegistryChecks(aOpenSSL, aGnuTLS: TQuicTLSBackend);
    // Native client handshake with X25519MLKEM768; returns the number of Initial datagrams in its first flight.
    function HybridHandshake(aServerBackend: TQuicTLSBackend): Integer;
  protected
    procedure TearDown; override;
  published
    procedure TestRegistry;
    procedure TestUnavailableBackend;
    procedure TestGnuTLSConnection;
    procedure TestGnuTLSClientConnection;
    procedure TestGnuTLSServerConnection;
    procedure TestGnuTLSEndpoint;
    procedure TestGnuTLSClientEndpoint;
    procedure TestGnuTLSServerEndpoint;
    procedure TestGnuTLSLargeTransfer;
    procedure TestGnuTLSEarlyDataEndpoint;
    procedure TestNativeConnection;
    procedure TestNativeClientConnection;
    procedure TestNativeServerConnection;
    procedure TestNativeGnuTLSServerConnection;
    procedure TestNativeGnuTLSClientConnection;
    procedure TestNativeEndpoint;
    procedure TestNativeClientEndpoint;
    procedure TestNativeServerEndpoint;
    procedure TestNativeLargeTransfer;
    procedure TestNativeHybridInitial;
    procedure TestNativeHybridOpenSSLServer;
  end;

implementation

{ TUnavailableBackend }

function TUnavailableBackend.DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext;

begin
  Result:=nil;
end;


function TUnavailableBackend.Name: String;

begin
  Result:='Unavailable';
end;


function TUnavailableBackend.Load: Boolean;

begin
  Result:=False;
end;


function TUnavailableBackend.CipherFactory: IQuicCipherFactory;

begin
  Result:=nil;
end;


{ TTestQuicBackends }

procedure TTestQuicBackends.TearDown;

begin
  FreeAndNil(FNet);
end;


function TTestQuicBackends.ServerTLS: TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=['echo'];
  Result.CertificateFile:=TestDataDir+'server.crt';
  Result.PrivateKeyFile:=TestDataDir+'server.key';
end;


function TTestQuicBackends.ClientTLS: TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=['echo'];
  Result.ServerName:='localhost';
  Result.VerifyPeer:=True;
  Result.CAFile:=TestDataDir+'server.crt';
end;


procedure TTestQuicBackends.TestRegistry;

var
  lOpenSSL, lGnuTLS, lNative: TQuicTLSBackend;

begin
  lOpenSSL:=OpenSSLBackend;
  lGnuTLS:=GnuTLSBackend;
  lNative:=NativeBackend;
  AssertNotNull('Native backend registered',lNative);
  QuicUnregisterTLSBackend(lNative);
  try
    RegistryChecks(lOpenSSL,lGnuTLS);
  finally
    QuicRegisterTLSBackend(lNative);
    QuicSetDefaultTLSBackend('OpenSSL');
  end;
  AssertSame('Native found again',lNative,QuicFindTLSBackend('native'));
end;


procedure TTestQuicBackends.RegistryChecks(aOpenSSL, aGnuTLS: TQuicTLSBackend);

begin
  AssertSame('Names are case-insensitive',aGnuTLS,QuicFindTLSBackend('gnutls'));
  AssertNull('Unknown name',QuicFindTLSBackend('none'));
  QuicSetDefaultTLSBackend('GnuTLS');
  AssertSame('GnuTLS default',aGnuTLS,QuicDefaultTLSBackend);
  QuicUnregisterTLSBackend(aGnuTLS);
  AssertNull('GnuTLS unregistered',QuicFindTLSBackend('GnuTLS'));
  AssertSame('Previous backend becomes the default',aOpenSSL,QuicDefaultTLSBackend);
  QuicUnregisterTLSBackend(aOpenSSL);
  try
    try
      QuicDefaultTLSBackend;
      Fail('No backend registered');
    except
      on E: EQuicTLS do
        begin
        AssertTrue('Message names the units',Pos('FpQuic.GnuTLS',E.Message)>0);
        AssertTrue('Message names the native unit',Pos('FpQuic.Native',E.Message)>0);
        end;
    end;
    try
      QuicSetDefaultTLSBackend('OpenSSL');
      Fail('Unknown default');
    except
      on E: EQuicTLS do
        AssertEquals('Message','No QUIC TLS backend named OpenSSL',E.Message);
    end;
  finally
    QuicRegisterTLSBackend(aGnuTLS);
    QuicRegisterTLSBackend(aOpenSSL);
  end;
  AssertSame('Last registered is the default',aOpenSSL,QuicDefaultTLSBackend);
  QuicUnregisterTLSBackend(aGnuTLS);
  AssertSame('Default kept',aOpenSSL,QuicDefaultTLSBackend);
  QuicRegisterTLSBackend(aGnuTLS);
  QuicSetDefaultTLSBackend('OpenSSL');
end;


procedure TTestQuicBackends.TestUnavailableBackend;

var
  lBackend: TUnavailableBackend;

begin
  lBackend:=TUnavailableBackend.Create;
  try
    try
      TQuicServer.Create(ServerTLS,QuicDefaultEndpointParams,lBackend).Free;
      Fail('An unavailable backend must fail');
    except
      on E: EQuicTLS do
        AssertEquals('Message','The Unavailable library cannot be loaded or has no QUIC TLS support',E.Message);
    end;
  finally
    lBackend.Free;
  end;
end;


procedure TTestQuicBackends.NetworkExchange(aClientBackend, aServerBackend: TQuicTLSBackend);

var
  lId, lServerId: QWord;
  lBuf: array[0..15] of Byte;
  lText: String;

  procedure Send(aConnection: TQuicConnection; aStream: QWord; const aText: String);

  begin
    aConnection.WriteStream(aStream,TEncoding.UTF8.GetBytes(aText),False);
    FNet.Run;
  end;

  function Receive(aConnection: TQuicConnection; aStream: QWord): String;

  var
    lCount: Integer;

  begin
    Result:='';
    repeat
      lCount:=aConnection.ReadStream(aStream,@lBuf[0],SizeOf(lBuf));
      Result:=Result+TEncoding.UTF8.GetString(QuicBytesOf(@lBuf[0],lCount));
    until lCount=0;
  end;

begin
  FNet:=TTestNetwork.Create;
  FNet.ClientBackend:=aClientBackend;
  FNet.ServerBackend:=aServerBackend;
  FNet.ClientTLS:=ClientTLS;
  FNet.ServerTLS:=ServerTLS;
  FNet.Handshake;
  AssertTrue('Handshake confirmed',FNet.Client.Connection.HandshakeConfirmed);
  AssertEquals('ALPN','echo',FNet.Client.Connection.Alpn);
  AssertTrue('Stream opened',FNet.Client.Connection.OpenStream(True,lId));
  Send(FNet.Client.Connection,lId,'before');
  AssertTrue('Server stream',FNet.Server.Connection.AcceptStream(lServerId));
  AssertEquals('Server reads','before',Receive(FNet.Server.Connection,lServerId));
  AssertTrue('Client key update',FNet.Client.Connection.InitiateKeyUpdate);
  Send(FNet.Client.Connection,lId,'after');
  AssertTrue('Server followed the key update',FNet.Server.Connection.KeyPhase);
  lText:=Receive(FNet.Server.Connection,lServerId);
  AssertEquals('Data after the key update','after',lText);
  Send(FNet.Server.Connection,lServerId,'reply');
  AssertEquals('Client reads','reply',Receive(FNet.Client.Connection,lId));
end;


procedure TTestQuicBackends.TestGnuTLSConnection;

begin
  NetworkExchange(GnuTLSBackend,GnuTLSBackend);
end;


procedure TTestQuicBackends.TestGnuTLSClientConnection;

begin
  NetworkExchange(GnuTLSBackend,OpenSSLBackend);
end;


procedure TTestQuicBackends.TestGnuTLSServerConnection;

begin
  NetworkExchange(OpenSSLBackend,GnuTLSBackend);
end;


procedure TTestQuicBackends.Echo(aClientBackend, aServerBackend: TQuicTLSBackend; aSize: Integer);

var
  lServer: TQuicServer;
  lClient: TQuicClient;
  lConnection, lServerConnection: TQuicEndpointConnection;
  lStream, lServerStream: TQuicStreamAdapter;
  lData, lReceived: TBytes;
  lIndex: Integer;

  function ReadAll(aStream: TStream): TBytes;

  var
    lBuf: array[0..65535] of Byte;
    lCount: Integer;

  begin
    Result:=nil;
    repeat
      lCount:=aStream.Read(lBuf[0],SizeOf(lBuf));
      Result:=Concat(Result,QuicBytesOf(@lBuf[0],lCount));
    until lCount=0;
  end;

begin
  lData:=nil;
  SetLength(lData,aSize);
  for lIndex:=0 to aSize-1 do
    lData[lIndex]:=Byte(lIndex*7);
  lServer:=TQuicServer.Create(ServerTLS,QuicDefaultEndpointParams,aServerBackend);
  lClient:=nil;
  try
    AssertSame('Server backend',aServerBackend,lServer.TLSBackend);
    lServer.Listen('127.0.0.1',0);
    lClient:=TQuicClient.Create(ClientTLS,QuicDefaultEndpointParams,aClientBackend);
    lConnection:=lClient.Connect('127.0.0.1',lServer.Port,5000);
    AssertNotNull('Connected',lConnection);
    AssertEquals('ALPN','echo',lConnection.Alpn);
    lServerConnection:=lServer.Accept(5000);
    AssertNotNull('Accepted',lServerConnection);
    try
      lStream:=lConnection.OpenStream;
      try
        lStream.WriteBuffer(lData[0],aSize);
        lStream.Finish;
        lServerStream:=lServerConnection.AcceptStream(5000);
        AssertNotNull('Server stream',lServerStream);
        try
          lReceived:=ReadAll(lServerStream);
          AssertTrue('Server reads the data',QuicBytesEqual(lData,lReceived));
          lServerStream.WriteBuffer(lReceived[0],Length(lReceived));
          lServerStream.Finish;
        finally
          lServerStream.Free;
        end;
        AssertTrue('Client reads the echo',QuicBytesEqual(lData,ReadAll(lStream)));
      finally
        lStream.Free;
      end;
    finally
      lServerConnection.Free;
    end;
  finally
    lClient.Free;
    lServer.Free;
  end;
end;


procedure TTestQuicBackends.TestGnuTLSEndpoint;

begin
  Echo(GnuTLSBackend,GnuTLSBackend,100);
end;


procedure TTestQuicBackends.TestGnuTLSClientEndpoint;

begin
  Echo(GnuTLSBackend,OpenSSLBackend,100);
end;


procedure TTestQuicBackends.TestGnuTLSServerEndpoint;

begin
  Echo(OpenSSLBackend,GnuTLSBackend,100);
end;


procedure TTestQuicBackends.TestGnuTLSLargeTransfer;

begin
  Echo(GnuTLSBackend,GnuTLSBackend,1024*1024);
end;


procedure TTestQuicBackends.TestGnuTLSEarlyDataEndpoint;

var
  lServerTLS, lClientTLS: TQuicTLSConfig;
  lServer: TQuicServer;
  lClient: TQuicClient;
  lCache: TQuicSessionCache;
  lConnection, lServerConnection: TQuicEndpointConnection;
  lStream, lServerStream: TQuicStreamAdapter;
  lKey, lText: String;
  lEnd: QWord;

begin
  lServerTLS:=ServerTLS;
  lServerTLS.EnableEarlyData:=True;
  lClientTLS:=ClientTLS;
  lClientTLS.EnableEarlyData:=True;
  lServer:=TQuicServer.Create(lServerTLS,QuicDefaultEndpointParams,GnuTLSBackend);
  lCache:=TQuicSessionCache.Create;
  lClient:=nil;
  try
    lServer.Listen('127.0.0.1',0);
    lKey:='localhost|127.0.0.1|'+IntToStr(lServer.Port);
    lClient:=TQuicClient.Create(lClientTLS,QuicDefaultEndpointParams,GnuTLSBackend);
    lClient.SessionCache:=lCache;
    AssertNotNull('First connection',lClient.Connect('127.0.0.1',lServer.Port,5000));
    lServer.Accept(5000).Free;
    lEnd:=GetTickCount64+5000;
    while (Length(lCache.Load(lKey))=0) and (GetTickCount64<lEnd) do
      Sleep(10);
    AssertTrue('Ticket stored',Length(lCache.Load(lKey))>0);
    FreeAndNil(lClient);
    lClient:=TQuicClient.Create(lClientTLS,QuicDefaultEndpointParams,GnuTLSBackend);
    lClient.SessionCache:=lCache;
    lConnection:=lClient.Connect('127.0.0.1',lServer.Port,5000,True);
    AssertNotNull('Early connection',lConnection);
    lStream:=lConnection.OpenStream;
    AssertNotNull('Stream opened before the handshake',lStream);
    try
      lText:='early hello';
      lStream.WriteBuffer(lText[1],Length(lText));
      lStream.Finish;
      lServerConnection:=lServer.Accept(5000);
      AssertNotNull('Accepted',lServerConnection);
      try
        lServerStream:=lServerConnection.AcceptStream(5000);
        AssertNotNull('Server stream',lServerStream);
        try
          AssertTrue('Stream is early data',lServerStream.IsEarlyData);
          lServerStream.WriteBuffer(lText[1],Length(lText));
          lServerStream.Finish;
        finally
          lServerStream.Free;
        end;
        AssertTrue('Handshake',lConnection.WaitHandshake(5000));
        AssertTrue('Client sees 0-RTT accepted',lConnection.EarlyDataAccepted);
      finally
        lServerConnection.Free;
      end;
    finally
      lStream.Free;
    end;
  finally
    lClient.Free;
    lServer.Free;
    lCache.Free;
  end;
end;


procedure TTestQuicBackends.TestNativeConnection;

begin
  NetworkExchange(NativeBackend,NativeBackend);
end;


procedure TTestQuicBackends.TestNativeClientConnection;

begin
  NetworkExchange(NativeBackend,OpenSSLBackend);
end;


procedure TTestQuicBackends.TestNativeServerConnection;

begin
  NetworkExchange(OpenSSLBackend,NativeBackend);
end;


procedure TTestQuicBackends.TestNativeGnuTLSServerConnection;

begin
  NetworkExchange(NativeBackend,GnuTLSBackend);
end;


procedure TTestQuicBackends.TestNativeGnuTLSClientConnection;

begin
  NetworkExchange(GnuTLSBackend,NativeBackend);
end;


procedure TTestQuicBackends.TestNativeEndpoint;

begin
  Echo(NativeBackend,NativeBackend,100);
end;


procedure TTestQuicBackends.TestNativeClientEndpoint;

begin
  Echo(NativeBackend,OpenSSLBackend,100);
end;


procedure TTestQuicBackends.TestNativeServerEndpoint;

begin
  Echo(OpenSSLBackend,NativeBackend,100);
end;


procedure TTestQuicBackends.TestNativeLargeTransfer;

begin
  Echo(NativeBackend,NativeBackend,1024*1024);
end;


function TTestQuicBackends.HybridHandshake(aServerBackend: TQuicTLSBackend): Integer;

var
  lRound, lIndex: Integer;

begin
  FNet:=TTestNetwork.Create;
  FNet.ClientBackend:=NativeBackend;
  FNet.ServerBackend:=aServerBackend;
  FNet.ClientTLS:=ClientTLS;
  FNet.ServerTLS:=ServerTLS;
  FNet.Start;
  FNet.Client.Collect(FNet.Now);
  Result:=0;
  for lIndex:=0 to Length(FNet.Client.Outbox)-1 do
    if (FNet.Client.Outbox[lIndex][0] and $F0)=$C0 then
      Inc(Result);
  lRound:=0;
  while ((FNet.Server.Connection=nil)
         or not (FNet.Client.Connection.HandshakeConfirmed and FNet.Server.Connection.HandshakeComplete))
        and (lRound<100) do
    begin
    if not FNet.Step then
      FNet.FireTimer;
    Inc(lRound);
    end;
  AssertTrue('Handshake confirmed',FNet.Client.Connection.HandshakeConfirmed);
  AssertTrue('Client group X25519MLKEM768',
    (FNet.Client.TLSObject as TQuicNativeTLS).Connection.Group=tgX25519MLKEM768);
end;


procedure TTestQuicBackends.TestNativeHybridInitial;

begin
  AssertEquals('ClientHello in two Initial datagrams',2,HybridHandshake(NativeBackend));
  AssertTrue('Server group X25519MLKEM768',
    (FNet.Server.TLSObject as TQuicNativeTLS).Connection.Group=tgX25519MLKEM768);
end;


procedure TTestQuicBackends.TestNativeHybridOpenSSLServer;

begin
  AssertEquals('ClientHello in two Initial datagrams to OpenSSL',2,HybridHandshake(OpenSSLBackend));
end;


initialization
  RegisterTest(TTestQuicBackends);
end.
