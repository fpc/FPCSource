{
  This file is part of the Free Component Library.
  Tests for the TLS backend registry, and for connections and endpoints using the GnuTLS backend.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit utquicbackends;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, FpQuic.Consts, FpQuic.Buffers, FpQuic.Crypto, FpQuic.TLS,
  FpQuic.Connection, FpQuic.Endpoint, utquichelpers, utquicnetwork;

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

  // Backend registry tests, and GnuTLS connections and endpoints, also against OpenSSL.
  TTestQuicBackends = class(TTestCase)
  private
    FNet: TTestNetwork;
    function ServerTLS: TQuicTLSConfig;
    function ClientTLS: TQuicTLSConfig;
    procedure Echo(aClientBackend, aServerBackend: TQuicTLSBackend; aSize: Integer);
    procedure NetworkExchange(aClientBackend, aServerBackend: TQuicTLSBackend);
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
  lOpenSSL, lGnuTLS: TQuicTLSBackend;

begin
  lOpenSSL:=OpenSSLBackend;
  lGnuTLS:=GnuTLSBackend;
  AssertSame('Names are case-insensitive',lGnuTLS,QuicFindTLSBackend('gnutls'));
  AssertNull('Unknown name',QuicFindTLSBackend('none'));
  QuicSetDefaultTLSBackend('GnuTLS');
  AssertSame('GnuTLS default',lGnuTLS,QuicDefaultTLSBackend);
  QuicUnregisterTLSBackend(lGnuTLS);
  AssertNull('GnuTLS unregistered',QuicFindTLSBackend('GnuTLS'));
  AssertSame('Previous backend becomes the default',lOpenSSL,QuicDefaultTLSBackend);
  QuicUnregisterTLSBackend(lOpenSSL);
  try
    try
      QuicDefaultTLSBackend;
      Fail('No backend registered');
    except
      on E: EQuicTLS do
        AssertTrue('Message names the units',Pos('FpQuic.GnuTLS',E.Message)>0);
    end;
    try
      QuicSetDefaultTLSBackend('OpenSSL');
      Fail('Unknown default');
    except
      on E: EQuicTLS do
        AssertEquals('Message','No QUIC TLS backend named OpenSSL',E.Message);
    end;
  finally
    QuicRegisterTLSBackend(lGnuTLS);
    QuicRegisterTLSBackend(lOpenSSL);
  end;
  AssertSame('Last registered is the default',lOpenSSL,QuicDefaultTLSBackend);
  QuicUnregisterTLSBackend(lGnuTLS);
  AssertSame('Default kept',lOpenSSL,QuicDefaultTLSBackend);
  QuicRegisterTLSBackend(lGnuTLS);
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


initialization
  RegisterTest(TTestQuicBackends);
end.
