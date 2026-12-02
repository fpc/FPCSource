{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 handler for TFPCustomHttpServer: serves the server's requests over QUIC and advertises it with Alt-Svc.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit Http3.Server;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, System.SyncObjs, System.Net.Sslbase, FpWeb.Http.Defs, FpWeb.Http.Server, FpWeb.Route,
  FpQuic.TransportParams, FpQuic.OpenSSL, FpQuic.Endpoint, Http3.Consts,
  Http3.Connection;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, SyncObjs, sslbase, httpdefs, fphttpserver, httproute, FpQuic.TransportParams, FpQuic.OpenSSL,
  FpQuic.Endpoint, Http3.Consts, Http3.Connection;
{$ENDIF FPC_DOTTEDUNITS}

const
  DefaultH3Port = 443;
  DefaultH3MaxConcurrentStreams = 100;
  DefaultH3MaxFieldSectionSize = 65536;
  DefaultH3IdleTimeout = 30000;
  DefaultH3AltSvcMaxAge = 86400;
  DefaultH3ShutdownTimeout = 5000;

type
  // Error raised when the handler cannot start.
  EHTTP3Handler = class(Exception);

  TCustomHTTP3Handler = class;

  // Accepts QUIC connections and reaps finished connection threads.
  TH3AcceptThread = class(TThread)
  private
    FHandler: TCustomHTTP3Handler;
  protected
    procedure Execute; override;
  public
    // Creates and starts the thread accepting connections for aHandler.
    constructor Create(aHandler: TCustomHTTP3Handler);
  end;

  // Serves the requests of WebServer over HTTP/3.
  TCustomHTTP3Handler = class(TComponent)
  private
    FWebServer: TFPCustomHttpServer;
    FAddress: String;
    FPort: Word;
    FMaxConcurrentStreams: Cardinal;
    FMaxFieldSectionSize: QWord;
    FMaxBodySize: QWord;
    FIdleTimeout: Cardinal;
    FEnableEarlyData: Boolean;
    FAdvertiseAltSvc: Boolean;
    FAltSvcMaxAge: Cardinal;
    FShutdownTimeout: Cardinal;
    FOnError: TH3ErrorEvent;
    FServer: TQuicServer;
    FAcceptThread: TH3AcceptThread;
    FConnections: TFPList;
    FLock: TCriticalSection;
    FInterceptorName: String;
    function GetActive: Boolean;
    function GetListenPort: Word;
    procedure SetActive(aValue: Boolean);
    procedure SetWebServer(aValue: TFPCustomHttpServer);
    procedure CheckInactive;
    function TLSConfig: TQuicTLSConfig;
    function TransportParams: TQuicTransportParams;
    procedure Start;
    procedure Stop;
    procedure AddConnection(aConnection: TQuicEndpointConnection);
    procedure ReapConnections;
    procedure AltSvcIntercept(aRequest: TRequest; aResponse: TResponse; var aContinue: Boolean);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    // Server whose requests are served; its CertificateData provides the certificate and private key.
    property WebServer: TFPCustomHttpServer read FWebServer write SetWebServer;
    // Starts or stops serving.
    property Active: Boolean read GetActive write SetActive;
    // IP address literal to listen on; '::' for IPv6 and IPv4.
    property Address: String read FAddress write FAddress;
    // UDP port to listen on; 0 picks a free port (see ListenPort).
    property Port: Word read FPort write FPort default DefaultH3Port;
    // Largest number of concurrent requests of one connection.
    property MaxConcurrentStreams: Cardinal read FMaxConcurrentStreams write FMaxConcurrentStreams
      default DefaultH3MaxConcurrentStreams;
    // Largest request field section accepted, in bytes.
    property MaxFieldSectionSize: QWord read FMaxFieldSectionSize write FMaxFieldSectionSize;
    // Largest request body accepted, in bytes; larger requests get 413.
    property MaxBodySize: QWord read FMaxBodySize write FMaxBodySize;
    // Idle timeout of connections, in milliseconds.
    property IdleTimeout: Cardinal read FIdleTimeout write FIdleTimeout default DefaultH3IdleTimeout;
    // Accept 0-RTT requests; unsafe methods sent in 0-RTT get 425 Too Early.
    property EnableEarlyData: Boolean read FEnableEarlyData write FEnableEarlyData default False;
    // Add an Alt-Svc header to responses routed through HTTPRouter for other HTTP versions.
    property AdvertiseAltSvc: Boolean read FAdvertiseAltSvc write FAdvertiseAltSvc default True;
    // Lifetime of the Alt-Svc advertisement, in seconds.
    property AltSvcMaxAge: Cardinal read FAltSvcMaxAge write FAltSvcMaxAge default DefaultH3AltSvcMaxAge;
    // Time given to connections to finish their requests when the handler stops, in milliseconds.
    property ShutdownTimeout: Cardinal read FShutdownTimeout write FShutdownTimeout default DefaultH3ShutdownTimeout;
    // Called from connection and request threads when a connection or a stream fails.
    property OnError: TH3ErrorEvent read FOnError write FOnError;
  public
    // Creates an inactive handler.
    constructor Create(AOwner: TComponent); override;
    // Stops the handler.
    destructor Destroy; override;
    // UDP port the handler listens on while active.
    property ListenPort: Word read GetListenPort;
    // Number of open connections.
    function ConnectionCount: Integer;
  end;

  // HTTP/3 handler with published properties.
  TFPHTTP3Handler = class(TCustomHTTP3Handler)
  published
    property WebServer;
    property Active;
    property Address;
    property Port;
    property MaxConcurrentStreams;
    property MaxFieldSectionSize;
    property MaxBodySize;
    property IdleTimeout;
    property EnableEarlyData;
    property AdvertiseAltSvc;
    property AltSvcMaxAge;
    property ShutdownTimeout;
    property OnError;
  end;

implementation

const
  AcceptWait = 100;

{ TH3AcceptThread }

constructor TH3AcceptThread.Create(aHandler: TCustomHTTP3Handler);

begin
  FHandler:=aHandler;
  inherited Create(False);
end;


procedure TH3AcceptThread.Execute;

var
  lConnection: TQuicEndpointConnection;

begin
  while not Terminated do
    begin
    lConnection:=FHandler.FServer.Accept(AcceptWait);
    if lConnection<>nil then
      FHandler.AddConnection(lConnection);
    FHandler.ReapConnections;
    end;
end;


{ TCustomHTTP3Handler }

constructor TCustomHTTP3Handler.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FAddress:='::';
  FPort:=DefaultH3Port;
  FMaxConcurrentStreams:=DefaultH3MaxConcurrentStreams;
  FMaxFieldSectionSize:=DefaultH3MaxFieldSectionSize;
  FMaxBodySize:=DefaultMaxBodySize;
  FIdleTimeout:=DefaultH3IdleTimeout;
  FAdvertiseAltSvc:=True;
  FAltSvcMaxAge:=DefaultH3AltSvcMaxAge;
  FShutdownTimeout:=DefaultH3ShutdownTimeout;
  FConnections:=TFPList.Create;
  FLock:=TCriticalSection.Create;
  FInterceptorName:='HTTP3AltSvc'+HexStr(Self);
end;


destructor TCustomHTTP3Handler.Destroy;

begin
  Active:=False;
  FConnections.Free;
  FLock.Free;
  inherited Destroy;
end;


procedure TCustomHTTP3Handler.Notification(AComponent: TComponent; Operation: TOperation);

begin
  inherited Notification(AComponent,Operation);
  if (Operation=opRemove) and (AComponent=FWebServer) then
    begin
    Active:=False;
    FWebServer:=nil;
    end;
end;


procedure TCustomHTTP3Handler.CheckInactive;

begin
  if Active then
    raise EHTTP3Handler.Create('Operation not allowed while the HTTP/3 handler is active');
end;


procedure TCustomHTTP3Handler.SetWebServer(aValue: TFPCustomHttpServer);

begin
  if aValue=FWebServer then
    Exit;
  CheckInactive;
  if FWebServer<>nil then
    FWebServer.RemoveFreeNotification(Self);
  FWebServer:=aValue;
  if FWebServer<>nil then
    FWebServer.FreeNotification(Self);
end;


function TCustomHTTP3Handler.GetActive: Boolean;

begin
  Result:=FServer<>nil;
end;


function TCustomHTTP3Handler.GetListenPort: Word;

begin
  if FServer<>nil then
    Result:=FServer.Port
  else
    Result:=0;
end;


procedure TCustomHTTP3Handler.SetActive(aValue: Boolean);

begin
  if aValue=Active then
    Exit;
  if aValue then
    Start
  else
    Stop;
end;


function TCustomHTTP3Handler.TLSConfig: TQuicTLSConfig;

var
  lData: TCertificateData;

begin
  lData:=FWebServer.CertificateData;
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=[H3_ALPN];
  Result.CertificateFile:=lData.Certificate.FileName;
  Result.PrivateKeyFile:=lData.PrivateKey.FileName;
  Result.CertificateData:=lData.Certificate.Value;
  Result.PrivateKeyData:=lData.PrivateKey.Value;
  Result.EnableEarlyData:=FEnableEarlyData;
  if (Result.CertificateFile='') and (Length(Result.CertificateData)=0) then
    raise EHTTP3Handler.Create('HTTP/3 needs a certificate in WebServer.CertificateData');
end;


function TCustomHTTP3Handler.TransportParams: TQuicTransportParams;

begin
  Result:=QuicDefaultEndpointParams;
  Result.InitialMaxStreamsBidi:=FMaxConcurrentStreams;
  Result.InitialMaxStreamsUni:=16;
  Result.MaxIdleTimeout:=FIdleTimeout;
end;


procedure TCustomHTTP3Handler.Start;

var
  lServer: TQuicServer;

begin
  if FWebServer=nil then
    raise EHTTP3Handler.Create('HTTP/3 handler without WebServer');
  lServer:=TQuicServer.Create(TLSConfig,TransportParams);
  try
    lServer.Listen(FAddress,FPort);
  except
    lServer.Free;
    raise;
  end;
  FServer:=lServer;
  FAcceptThread:=TH3AcceptThread.Create(Self);
  if FAdvertiseAltSvc then
    HTTPRouter.RegisterInterceptor(FInterceptorName,@AltSvcIntercept,iaBefore);
end;


procedure TCustomHTTP3Handler.Stop;

var
  lConnection: TH3ServerConnection;
  lEnd: QWord;
  I: Integer;

begin
  HTTPRouter.UnRegisterInterceptor(FInterceptorName);
  FAcceptThread.Terminate;
  FAcceptThread.WaitFor;
  FreeAndNil(FAcceptThread);
  for I:=0 to FConnections.Count-1 do
    TH3ServerConnection(FConnections[I]).Stop;
  lEnd:=GetTickCount64+FShutdownTimeout;
  for I:=0 to FConnections.Count-1 do
    begin
    lConnection:=TH3ServerConnection(FConnections[I]);
    while not lConnection.Finished and (GetTickCount64<lEnd) do
      FServer.WaitSignal;
    if not lConnection.Finished then
      lConnection.Connection.Close(H3_NO_ERROR,'Shutdown');
    lConnection.WaitFor;
    lConnection.Free;
    end;
  FConnections.Clear;
  FreeAndNil(FServer);
end;


procedure TCustomHTTP3Handler.AddConnection(aConnection: TQuicEndpointConnection);

var
  lConfig: TH3ConnectionConfig;

begin
  lConfig.WebServer:=FWebServer;
  lConfig.MaxFieldSectionSize:=FMaxFieldSectionSize;
  lConfig.MaxBodySize:=FMaxBodySize;
  FLock.Enter;
  try
    FConnections.Add(TH3ServerConnection.Create(FServer,aConnection,lConfig,FOnError));
  finally
    FLock.Leave;
  end;
end;


procedure TCustomHTTP3Handler.ReapConnections;

var
  lConnection: TH3ServerConnection;
  I: Integer;

begin
  FLock.Enter;
  try
    for I:=FConnections.Count-1 downto 0 do
      begin
      lConnection:=TH3ServerConnection(FConnections[I]);
      if lConnection.Finished then
        begin
        FConnections.Delete(I);
        lConnection.Free;
        end;
      end;
  finally
    FLock.Leave;
  end;
end;


function TCustomHTTP3Handler.ConnectionCount: Integer;

begin
  FLock.Enter;
  try
    Result:=FConnections.Count;
  finally
    FLock.Leave;
  end;
end;


procedure TCustomHTTP3Handler.AltSvcIntercept(aRequest: TRequest; aResponse: TResponse; var aContinue: Boolean);

begin
  if aRequest.HttpVersion<>'3' then
    aResponse.SetCustomHeader('Alt-Svc',Format('h3=":%d"; ma=%d',[ListenPort,FAltSvcMaxAge]));
end;


end.
