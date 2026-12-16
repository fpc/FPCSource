{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    Tests for Http3.Client and Http3.WebClient against TFPHTTP3Handler and a TLS TCP server over loopback.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit uth3client;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, httpdefs, fphttpserver, fphttpclient, fpwebclient, Http3.Server,
  Http3.Client, Http3.WebClient, uth3helpers;

type
  // Runs TFPHttpServer.Active in its own thread.
  TTcpServerThread = class(TThread)
  private
    FServer: TFPHttpServer;
  protected
    procedure Execute; override;
  public
    constructor Create(aServer: TFPHttpServer);
  end;

  // Sends requests with its own client sharing a pool.
  TClientThread = class(TThread)
  private
    FPool: TH3ClientPool;
    FURL: String;
    FResults: TStringList;
    FError: String;
  protected
    procedure Execute; override;
  public
    constructor Create(aPool: TH3ClientPool; const aURL: String);
    destructor Destroy; override;
  end;

  TTestH3Client = class(TTestCase)
  private
    FWebServer: TFPHttpServer;
    FHandler: TFPHTTP3Handler;
    FClient: TFPHTTP3Client;
    FTcp: TTcpServerThread;
    FTcpPort: Word;
    FAltSvc: String;
    FAltSvcExtra: String;
    FSawEarly: Boolean;
    FTicketStored: Boolean;
    FDataEvents: Integer;
    FSentEvents: Integer;
    procedure HandleRequest(Sender: TObject; var aRequest: TFPHTTPConnectionRequest;
      var aResponse: TFPHTTPConnectionResponse);
    procedure HandlePassword(Sender: TObject; var aRepeatRequest: Boolean);
    procedure HandleData(Sender: TObject; const aContentLength, aCurrentPos: Int64);
    procedure HandleSent(Sender: TObject; const aContentLength, aCurrentPos: Int64);
    procedure TicketStored(Sender: TObject; const aKey: String; var aTicket: TBytes);
    procedure StartTcp;
    procedure WaitTicket;
    function H3URL(const aPath: String): String;
    function TcpURL(const aPath: String): String;
    procedure ExpectError(const aURL: String; aClass: ExceptClass);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestGet;
    procedure TestHead;
    procedure TestPost;
    procedure TestLargeResponse;
    procedure TestResponseLimit;
    procedure TestRedirect;
    procedure TestCookies;
    procedure TestPassword;
    procedure TestUnexpectedStatus;
    procedure TestRequestHeaders;
    procedure TestEventStreamType;
    procedure TestConnectionReuse;
    procedure TestSharedPool;
    procedure TestThreads;
    procedure TestExplicitErrors;
    procedure TestConnectFailure;
    procedure TestUnresolvable;
    procedure TestAutoMode;
    procedure TestAutoAlternativeHost;
    procedure TestAutoWithoutAltSvc;
    procedure TestAutoFallback;
    procedure TestEarlyData;
    procedure TestWebClient;
  end;

implementation

uses
  Sockets;

const
  Timeout = 10000;
  LargeSize = 300000;

// Returns a TCP port that is free on the loopback interface.
function FreePort: Word;

var
  lSocket: TSocket;
  lAddr: TInetSockAddr;
  lLen: TSockLen;

begin
  Result:=0;
  lSocket:=fpSocket(AF_INET,SOCK_STREAM,0);
  try
    lAddr:=Default(TInetSockAddr);
    lAddr.sin_family:=AF_INET;
    lAddr.sin_addr:=StrToNetAddr('127.0.0.1');
    fpBind(lSocket,@lAddr,SizeOf(lAddr));
    lLen:=SizeOf(lAddr);
    fpGetSockName(lSocket,@lAddr,@lLen);
    Result:=NToHs(lAddr.sin_port);
  finally
    CloseSocket(lSocket);
  end;
end;


{ TTcpServerThread }

constructor TTcpServerThread.Create(aServer: TFPHttpServer);

begin
  FServer:=aServer;
  inherited Create(False);
end;


procedure TTcpServerThread.Execute;

begin
  FServer.Active:=True;
end;


{ TClientThread }

constructor TClientThread.Create(aPool: TH3ClientPool; const aURL: String);

begin
  FPool:=aPool;
  FURL:=aURL;
  FResults:=TStringList.Create;
  inherited Create(False);
end;


destructor TClientThread.Destroy;

begin
  FResults.Free;
  inherited Destroy;
end;


procedure TClientThread.Execute;

var
  lClient: TFPHTTP3Client;
  I: Integer;

begin
  lClient:=TFPHTTP3Client.Create(nil);
  try
    lClient.Pool:=FPool;
    lClient.Discovery:=h3dExplicitOnly;
    lClient.IOTimeout:=Timeout;
    lClient.ConnectTimeout:=Timeout;
    try
      for I:=1 to 5 do
        FResults.Add(Trim(lClient.Get(FURL+IntToStr(I))));
    except
      on E: Exception do
        FError:=E.Message;
    end;
  finally
    lClient.Free;
  end;
end;


{ TTestH3Client }

procedure TTestH3Client.SetUp;

begin
  NeedOpenSSL;
  FAltSvc:='';
  FAltSvcExtra:='';
  FSawEarly:=False;
  FTicketStored:=False;
  FDataEvents:=0;
  FSentEvents:=0;
  FTcp:=nil;
  FWebServer:=TFPHttpServer.Create(nil);
  FWebServer.OnRequest:=@HandleRequest;
  FWebServer.CertificateData.Certificate.FileName:=TestDataDir+'server.crt';
  FWebServer.CertificateData.PrivateKey.FileName:=TestDataDir+'server.key';
  FHandler:=TFPHTTP3Handler.Create(nil);
  FHandler.WebServer:=FWebServer;
  FHandler.Address:='127.0.0.1';
  FHandler.Port:=0;
  FHandler.AdvertiseAltSvc:=False;
  FClient:=TFPHTTP3Client.Create(nil);
  FClient.Discovery:=h3dExplicitOnly;
  FClient.IOTimeout:=Timeout;
  FClient.ConnectTimeout:=Timeout;
end;


procedure TTestH3Client.TearDown;

begin
  FClient.Free;
  if FTcp<>nil then
    begin
    FWebServer.Active:=False;
    FTcp.WaitFor;
    FTcp.Free;
    end;
  FHandler.Free;
  FWebServer.Free;
end;


procedure TTestH3Client.HandleRequest(Sender: TObject; var aRequest: TFPHTTPConnectionRequest;
  var aResponse: TFPHTTPConnectionResponse);

var
  lData: TBytes;
  I: Integer;

begin
  if (FAltSvc<>'') and (aRequest.HttpVersion<>'3') then
    begin
    aResponse.CustomHeaders.Add('Alt-Svc='+FAltSvc);
    if FAltSvcExtra<>'' then
      aResponse.CustomHeaders.Add('Alt-Svc='+FAltSvcExtra);
    end;
  aResponse.ContentType:='text/plain';
  if aRequest.PathInfo='/large' then
    begin
    lData:=nil;
    SetLength(lData,LargeSize);
    for I:=0 to LargeSize-1 do
      lData[I]:=I and $FF;
    aResponse.ContentStream:=TBytesStream.Create(lData);
    aResponse.FreeContentStream:=True;
    end
  else if aRequest.PathInfo='/redirect' then
    begin
    aResponse.Code:=302;
    aResponse.Location:='/echo';
    end
  else if aRequest.PathInfo='/cookie' then
    with aResponse.Cookies.Add do
      begin
      Name:='id';
      Value:='42';
      end
  else if aRequest.PathInfo='/auth' then
    begin
    if aRequest.Authorization='' then
      begin
      aResponse.Code:=401;
      aResponse.WWWAuthenticate:='Basic realm="test"';
      end
    else
      aResponse.Content:=aRequest.Authorization;
    end
  else if aRequest.PathInfo='/missing' then
    aResponse.Code:=404
  else if aRequest.PathInfo='/headers' then
    aResponse.Content:='X-Test='+aRequest.GetFieldByName('X-Test')+';Cookie='+aRequest.Cookie
      +';Host='+aRequest.Host
  else if aRequest.PathInfo='/events' then
    begin
    aResponse.ContentType:='text/event-stream';
    aResponse.Content:='data: x';
    end
  else if aRequest.PathInfo='/early' then
    begin
    FSawEarly:=aRequest.IsEarlyData;
    aResponse.Content:='early';
    end
  else if aRequest.PathInfo='/tooearly' then
    begin
    if aRequest.IsEarlyData then
      aResponse.Code:=425
    else
      aResponse.Content:='late';
    end
  else
    aResponse.Content:=aRequest.Method+' '+aRequest.URL+' '+aRequest.Content;
end;


procedure TTestH3Client.HandlePassword(Sender: TObject; var aRepeatRequest: Boolean);

begin
  FClient.UserName:='user';
  FClient.Password:='secret';
  aRepeatRequest:=True;
end;


procedure TTestH3Client.HandleData(Sender: TObject; const aContentLength, aCurrentPos: Int64);

begin
  Inc(FDataEvents);
end;


procedure TTestH3Client.HandleSent(Sender: TObject; const aContentLength, aCurrentPos: Int64);

begin
  Inc(FSentEvents);
end;


procedure TTestH3Client.TicketStored(Sender: TObject; const aKey: String; var aTicket: TBytes);

begin
  FTicketStored:=True;
end;


procedure TTestH3Client.StartTcp;

begin
  FTcpPort:=FreePort;
  FWebServer.Address:='127.0.0.1';
  FWebServer.Port:=FTcpPort;
  FWebServer.UseSSL:=True;
  FWebServer.AcceptIdleTimeout:=100;
  FWebServer.ThreadMode:=tmThread;
  FTcp:=TTcpServerThread.Create(FWebServer);
  Sleep(200);
end;


procedure TTestH3Client.WaitTicket;

var
  lEnd: QWord;

begin
  lEnd:=GetTickCount64+Timeout;
  while not FTicketStored and (GetTickCount64<lEnd) do
    Sleep(10);
  AssertTrue('Session ticket received',FTicketStored);
  FTicketStored:=False;
end;


function TTestH3Client.H3URL(const aPath: String): String;

begin
  if not FHandler.Active then
    FHandler.Active:=True;
  Result:=Format('https://localhost:%d%s',[FHandler.ListenPort,aPath]);
end;


function TTestH3Client.TcpURL(const aPath: String): String;

begin
  Result:=Format('https://localhost:%d%s',[FTcpPort,aPath]);
end;


procedure TTestH3Client.ExpectError(const aURL: String; aClass: ExceptClass);

begin
  try
    FClient.Get(aURL);
    Fail('No error for '+aURL);
  except
    on E: Exception do
      if not (E is aClass) then
        Fail('Expected '+aClass.ClassName+', got '+E.ClassName+': '+E.Message);
  end;
end;


procedure TTestH3Client.TestGet;

begin
  AssertEquals('Body','GET /echo?x=1',Trim(FClient.Get(H3URL('/echo?x=1'))));
  AssertEquals('Status',200,FClient.ResponseStatusCode);
  AssertEquals('Status text','OK',FClient.ResponseStatusText);
  AssertEquals('Protocol version','3',FClient.ServerHTTPVersion);
  AssertTrue('Sent over HTTP/3',FClient.UsedHTTP3);
  AssertEquals('Content type','text/plain',FClient.GetHeader(FClient.ResponseHeaders,'Content-Type'));
end;


procedure TTestH3Client.TestHead;

var
  lStream: TBytesStream;

begin
  lStream:=TBytesStream.Create;
  try
    FClient.HTTPMethod('HEAD',H3URL('/echo'),lStream,[200]);
    AssertEquals('No body',0,lStream.Size);
    AssertEquals('Status',200,FClient.ResponseStatusCode);
  finally
    lStream.Free;
  end;
end;


procedure TTestH3Client.TestPost;

var
  lBody: TStringStream;

begin
  lBody:=TStringStream.Create('hello');
  try
    FClient.OnDataSent:=@HandleSent;
    FClient.RequestBody:=lBody;
    AssertEquals('Echoed body','POST /echo hello',Trim(FClient.Post(H3URL('/echo'))));
    AssertTrue('Progress events',FSentEvents>0);
  finally
    FClient.RequestBody:=nil;
    lBody.Free;
  end;
end;


procedure TTestH3Client.TestLargeResponse;

var
  lStream: TBytesStream;
  I: Integer;

begin
  FClient.OnDataReceived:=@HandleData;
  lStream:=TBytesStream.Create;
  try
    FClient.Get(H3URL('/large'),lStream);
    AssertEquals('Size',LargeSize,lStream.Size);
    for I:=0 to LargeSize-1 do
      if lStream.Bytes[I]<>(I and $FF) then
        Fail('Content differs at '+IntToStr(I));
    AssertTrue('Progress events',FDataEvents>0);
  finally
    lStream.Free;
  end;
end;


procedure TTestH3Client.TestResponseLimit;

begin
  FClient.MaxResponseSize:=1000;
  ExpectError(H3URL('/large'),EHTTPClient);
  FClient.MaxResponseSize:=0;
  AssertEquals('Connection usable after a cancelled response','GET /echo',Trim(FClient.Get(H3URL('/echo'))));
end;


procedure TTestH3Client.TestRedirect;

begin
  FClient.AllowRedirect:=True;
  AssertEquals('Redirect followed','GET /echo',Trim(FClient.Get(H3URL('/redirect'))));
end;


procedure TTestH3Client.TestCookies;

begin
  FClient.Get(H3URL('/cookie'));
  AssertEquals('Response cookie',1,FClient.ResponseCookies.Count);
  AssertEquals('Cookie name','id',FClient.ResponseCookies[0].Name);
  AssertTrue('Cookie sent back',Pos('Cookie=id=42',FClient.Get(H3URL('/headers')))>0);
end;


procedure TTestH3Client.TestPassword;

begin
  FClient.OnPassword:=@HandlePassword;
  AssertEquals('Credentials sent after 401','Basic dXNlcjpzZWNyZXQ=',Trim(FClient.Get(H3URL('/auth'))));
end;


procedure TTestH3Client.TestUnexpectedStatus;

begin
  ExpectError(H3URL('/missing'),EHTTPClient);
  AssertEquals('Status kept',404,FClient.ResponseStatusCode);
end;


procedure TTestH3Client.TestRequestHeaders;

var
  lBody: String;

begin
  FClient.AddHeader('X-Test','value');
  FClient.AddHeader('Connection','keep-alive');
  FClient.AddHeader('TE','gzip');
  FClient.AddHeader('Host','localhost');
  lBody:=FClient.Get(H3URL('/headers'));
  AssertTrue('User header sent: '+lBody,Pos('X-Test=value',lBody)>0);
  AssertTrue('User Host as authority: '+lBody,Pos('Host=localhost',lBody)>0);
  FClient.AddHeader('TE','trailers');
  AssertTrue('TE trailers accepted',Pos('X-Test=value',FClient.Get(H3URL('/headers')))>0);
end;


procedure TTestH3Client.TestEventStreamType;

begin
  AssertEquals('Event stream read as a body','data: x',Trim(FClient.Get(H3URL('/events'))));
end;


procedure TTestH3Client.TestConnectionReuse;

begin
  FClient.Get(H3URL('/echo'));
  FClient.Get(H3URL('/echo'));
  AssertEquals('One client connection',1,FClient.Pool.ConnectionCount);
  AssertEquals('One server connection',1,FHandler.ConnectionCount);
  FClient.Pool.Disconnect;
  AssertEquals('Disconnected',0,FClient.Pool.ConnectionCount);
  AssertEquals('Reconnects','GET /echo',Trim(FClient.Get(H3URL('/echo'))));
end;


procedure TTestH3Client.TestSharedPool;

var
  lPool: TH3ClientPool;
  lOther: TFPHTTP3Client;

begin
  lPool:=TH3ClientPool.Create;
  lOther:=TFPHTTP3Client.Create(nil);
  try
    FClient.Pool:=lPool;
    lOther.Pool:=lPool;
    lOther.Discovery:=h3dExplicitOnly;
    AssertSame('Pool assigned',lPool,lOther.Pool);
    FClient.Get(H3URL('/echo'));
    lOther.Get(H3URL('/echo'));
    AssertEquals('Connection shared',1,lPool.ConnectionCount);
  finally
    lOther.Free;
    FClient.Pool:=nil;
    lPool.Free;
  end;
end;


procedure TTestH3Client.TestThreads;

var
  lThreads: array[0..3] of TClientThread;
  I, J: Integer;

begin
  FClient.Get(H3URL('/echo'));
  for I:=0 to High(lThreads) do
    lThreads[I]:=TClientThread.Create(FClient.Pool,H3URL('/t'+IntToStr(I)+'?n='));
  for I:=0 to High(lThreads) do
    begin
    lThreads[I].WaitFor;
    AssertEquals('Thread '+IntToStr(I)+' error','',lThreads[I].FError);
    for J:=0 to 4 do
      AssertEquals('Thread result','GET /t'+IntToStr(I)+'?n='+IntToStr(J+1),lThreads[I].FResults[J]);
    lThreads[I].Free;
    end;
  AssertEquals('One connection for all threads',1,FClient.Pool.ConnectionCount);
end;


procedure TTestH3Client.TestExplicitErrors;

begin
  ExpectError('http://localhost/',EHTTPClient);
  FClient.UnixSocketPath:='/tmp/none';
  ExpectError(H3URL('/'),EHTTPClient);
  FClient.UnixSocketPath:='';
  FClient.Proxy.Host:='127.0.0.1';
  FClient.Proxy.Port:=3128;
  ExpectError(H3URL('/'),EHTTPClient);
end;


procedure TTestH3Client.TestConnectFailure;

begin
  FClient.ConnectTimeout:=300;
  ExpectError(Format('https://127.0.0.1:%d/',[FreePort]),EHTTP3Connect);
end;


procedure TTestH3Client.TestUnresolvable;

begin
  ExpectError('https://nonexistent.invalid/',EHTTP3Connect);
end;


procedure TTestH3Client.TestAutoMode;

var
  lEntry: TH3AltSvc;

begin
  StartTcp;
  FAltSvc:='h3-29=":1"';
  FHandler.Active:=True;
  FAltSvcExtra:=Format('h3=":%d"; ma=60',[FHandler.ListenPort]);
  FClient.Discovery:=h3dAuto;
  AssertEquals('First request','GET /echo',Trim(FClient.Get(TcpURL('/echo'))));
  AssertEquals('First request over TCP','1.1',FClient.ServerHTTPVersion);
  AssertFalse('Not HTTP/3',FClient.UsedHTTP3);
  AssertTrue('Alternative recorded',FClient.Pool.AltSvcCache.Lookup(Format('localhost:%d',[FTcpPort]),lEntry));
  AssertEquals('Alternative host','localhost',lEntry.Host);
  AssertEquals('Second request','GET /echo',Trim(FClient.Get(TcpURL('/echo'))));
  AssertEquals('Second request over HTTP/3','3',FClient.ServerHTTPVersion);
  AssertTrue('HTTP/3 used',FClient.UsedHTTP3);
end;


procedure TTestH3Client.TestAutoAlternativeHost;

begin
  StartTcp;
  FHandler.Active:=True;
  FAltSvc:=Format('h3="127.0.0.1:%d"',[FHandler.ListenPort]);
  FClient.Discovery:=h3dAuto;
  FClient.Get(TcpURL('/echo'));
  FClient.Get(TcpURL('/echo'));
  AssertEquals('Alternative host used','3',FClient.ServerHTTPVersion);
end;


procedure TTestH3Client.TestAutoWithoutAltSvc;

begin
  StartTcp;
  FClient.Discovery:=h3dAuto;
  FClient.Get(TcpURL('/echo'));
  FClient.Get(TcpURL('/echo'));
  AssertEquals('Still TCP','1.1',FClient.ServerHTTPVersion);
end;


procedure TTestH3Client.TestAutoFallback;

var
  lEntry: TH3AltSvc;

begin
  StartTcp;
  FAltSvc:=Format('h3=":%d"',[FreePort]);
  FClient.Discovery:=h3dAuto;
  FClient.ConnectTimeout:=300;
  FClient.Get(TcpURL('/echo'));
  AssertEquals('Falls back to TCP','GET /echo',Trim(FClient.Get(TcpURL('/echo'))));
  AssertEquals('Over TCP','1.1',FClient.ServerHTTPVersion);
  FAltSvc:='';
  AssertFalse('Alternative marked broken',FClient.Pool.AltSvcCache.Lookup(Format('localhost:%d',[FTcpPort]),lEntry));
end;


procedure TTestH3Client.TestEarlyData;

begin
  FHandler.EnableEarlyData:=True;
  FClient.EnableEarlyData:=True;
  FClient.Pool.SessionCache.OnStore:=@TicketStored;
  FClient.Get(H3URL('/echo'));
  WaitTicket;
  FClient.Pool.Disconnect;
  AssertEquals('Early request served','early',Trim(FClient.Get(H3URL('/early'))));
  AssertTrue('Request sent as 0-RTT',FSawEarly);
  WaitTicket;
  FClient.Pool.Disconnect;
  AssertEquals('425 repeated after the handshake','late',Trim(FClient.Get(H3URL('/tooearly'))));
  WaitTicket;
  FClient.Pool.Disconnect;
  FClient.RequestBody:=TStringStream.Create('x');
  try
    FClient.Post(H3URL('/early'));
    AssertFalse('POST not sent as 0-RTT',FSawEarly);
  finally
    FClient.RequestBody.Free;
    FClient.RequestBody:=nil;
  end;
end;


procedure TTestH3Client.TestWebClient;

var
  lWeb: TFPHTTP3WebClient;
  lRequest: TWebClientRequest;
  lResponse: TWebClientResponse;
  I: Integer;

begin
  lWeb:=TFPHTTP3WebClient.Create(nil);
  try
    lWeb.Discovery:=h3dExplicitOnly;
    lWeb.EnableEarlyData:=False;
    for I:=1 to 2 do
      begin
      lRequest:=lWeb.CreateRequest;
      try
        lResponse:=lWeb.ExecuteRequest('GET',H3URL('/echo'),lRequest);
        try
          AssertEquals('Status',200,lResponse.StatusCode);
          AssertEquals('Body','GET /echo',Trim(lResponse.GetContentAsString));
        finally
          lResponse.Free;
        end;
      finally
        lRequest.Free;
      end;
      end;
    AssertEquals('Requests share one connection',1,lWeb.Pool.ConnectionCount);
  finally
    lWeb.Free;
  end;
end;


initialization
  RegisterTest(TTestH3Client);
end.
