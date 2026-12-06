{ Tests TFPHttpServer with kept connections: pipelined requests and requests one after another, in every thread mode. }
unit tchttpserverkeepalive;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fphttpserver, ssockets;

type

  { TKeepAliveServer }

  TKeepAliveServer = class(TFPHttpServer)
  public
    // Number of connections the server still holds
    function Connections: Integer;
  end;

  { TKeepAliveServerThread }

  TKeepAliveServerThread = class(TThread)
  private
    FServer: TKeepAliveServer;
    procedure DoRequest(Sender: TObject; var aRequest: TFPHTTPConnectionRequest;
      var aResponse: TFPHTTPConnectionResponse);
  protected
    procedure Execute; override;
  public
    // Create a suspended thread with a keep-alive server on aPort in thread mode aMode
    constructor Create(aPort: Word; aMode: TThreadMode);
    destructor Destroy; override;
    // The server; Active is set to True in Execute
    property Server: TKeepAliveServer read FServer;
  end;

  { TTestHTTPServerKeepAlive }

  TTestHTTPServerKeepAlive = class(TTestCase)
  private
    FThread: TKeepAliveServerThread;
    FPort: Word;
    procedure StartServer(aMode: TThreadMode);
    procedure StopServer;
    function Connect: TInetSocket;
    function ReadResponse(aSocket: TInetSocket): String;
    procedure Send(aSocket: TInetSocket; const aData: String);
    procedure CheckBody(const aName, aExpected, aResponse: String);
    procedure CheckMode(aMode: TThreadMode; const aModeName: String);
    procedure CheckDestroy(aMode: TThreadMode; const aModeName: String);
  protected
    procedure TearDown; override;
  published
    procedure TestThreadMode;
    procedure TestThreadPoolMode;
    procedure TestPolledMode;
    procedure TestDestroyThreadPoolWithKeptConnection;
    procedure TestDestroyPolledWithKeptConnection;
  end;

implementation

uses
  Sockets;

const
  StartTimeoutMS = 5000;
  DestroyTimeoutMS = 15000;

type

  { TStopThread }

  TStopThread = class(TThread)
  private
    FServerThread: TKeepAliveServerThread;
  protected
    procedure Execute; override;
  public
    // Stops and frees aServerThread and its server in a separate thread
    constructor Create(aServerThread: TKeepAliveServerThread);
  end;


constructor TStopThread.Create(aServerThread: TKeepAliveServerThread);

begin
  FServerThread:=aServerThread;
  inherited Create(False);
end;


procedure TStopThread.Execute;

begin
  FServerThread.Server.Active:=False;
  FServerThread.WaitFor;
  FServerThread.Free;
end;


// Return a TCP port that is free on the loopback interface
function FreePort: Word;

var
  lSocket: TSocket;
  lAddr: TInetSockAddr;
  lLen: TSockLen;

begin
  Result:=0;
  lSocket:=fpSocket(AF_INET, SOCK_STREAM, 0);
  if lSocket<0 then
    Exit;
  try
    lAddr:=Default(TInetSockAddr);
    lAddr.sin_family:=AF_INET;
    lAddr.sin_port:=0;
    lAddr.sin_addr:=StrToNetAddr('127.0.0.1');
    if fpBind(lSocket, @lAddr, SizeOf(lAddr))<>0 then
      Exit;
    lLen:=SizeOf(lAddr);
    if fpGetSockName(lSocket, @lAddr, @lLen)=0 then
      Result:=NToHs(lAddr.sin_port);
  finally
    CloseSocket(lSocket);
  end;
end;


// A GET request for aPath
function GetRequest(const aPath: String): String;

begin
  Result:='GET '+aPath+' HTTP/1.1'#13#10'Host: localhost'#13#10#13#10;
end;


// A POST request for aPath with body aBody
function PostRequest(const aPath, aBody: String): String;

begin
  Result:='POST '+aPath+' HTTP/1.1'#13#10'Host: localhost'#13#10'Content-Type: text/plain'#13#10
    +'Content-Length: '+IntToStr(Length(aBody))+#13#10#13#10+aBody;
end;


{ TKeepAliveServer }

function TKeepAliveServer.Connections: Integer;

begin
  Result:=ConnectionCount;
end;


{ TKeepAliveServerThread }

constructor TKeepAliveServerThread.Create(aPort: Word; aMode: TThreadMode);

begin
  inherited Create(True);
  FServer:=TKeepAliveServer.Create(nil);
  FServer.Port:=aPort;
  FServer.Address:='127.0.0.1';
  FServer.ThreadMode:=aMode;
  FServer.KeepConnections:=True;
  FServer.KeepConnectionTimeout:=10000;
  FServer.OnRequest:=@DoRequest;
end;


destructor TKeepAliveServerThread.Destroy;

begin
  inherited Destroy;
  FreeAndNil(FServer);
end;


procedure TKeepAliveServerThread.DoRequest(Sender: TObject; var aRequest: TFPHTTPConnectionRequest;
  var aResponse: TFPHTTPConnectionResponse);

begin
  aResponse.ContentType:='text/plain';
  aResponse.Content:='r:'+aRequest.URI+':'+aRequest.Content;
end;


procedure TKeepAliveServerThread.Execute;

begin
  try
    FServer.Active:=True;
  except
    // the test sees a server that did not start
  end;
end;


{ TTestHTTPServerKeepAlive }

procedure TTestHTTPServerKeepAlive.StartServer(aMode: TThreadMode);

var
  lStart: QWord;

begin
  FPort:=FreePort;
  AssertTrue('A free port', FPort<>0);
  FThread:=TKeepAliveServerThread.Create(FPort,aMode);
  FThread.Start;
  lStart:=GetTickCount64;
  while not FThread.Server.Active and (GetTickCount64-lStart<StartTimeoutMS) do
    Sleep(10);
  AssertTrue('Server started', FThread.Server.Active);
  Sleep(50);
end;


procedure TTestHTTPServerKeepAlive.StopServer;

var
  lStart: QWord;
  lLeft: Integer;
  lStop: TStopThread;

begin
  if not Assigned(FThread) then
    Exit;
  // The server drops the closed client connections on its own
  lStart:=GetTickCount64;
  while (FThread.Server.Connections>0) and (GetTickCount64-lStart<StartTimeoutMS) do
    Sleep(20);
  lLeft:=FThread.Server.Connections;
  lStop:=TStopThread.Create(FThread);
  FThread:=nil;
  lStart:=GetTickCount64;
  while not lStop.Finished and (GetTickCount64-lStart<DestroyTimeoutMS) do
    Sleep(20);
  // A destroy that does not end keeps using lStop: leak it
  AssertTrue('The server is destroyed',lStop.Finished);
  lStop.Free;
  AssertEquals('The server drops closed kept connections',0,lLeft);
end;


procedure TTestHTTPServerKeepAlive.TearDown;

begin
  StopServer;
end;


// A connection to the test server; a read waits at most 3 seconds
function TTestHTTPServerKeepAlive.Connect: TInetSocket;

begin
  Result:=TInetSocket.Create('127.0.0.1',FPort);
  Result.IOTimeout:=3000;
end;


// One response: the headers and Content-Length bytes of body; '' when none arrives in time
function TTestHTTPServerKeepAlive.ReadResponse(aSocket: TInetSocket): String;

var
  lChar: AnsiChar;
  lPos, lLength: Integer;

begin
  Result:='';
  while (Pos(#13#10#13#10,Result)=0) and (aSocket.Read(lChar,1)=1) do
    Result:=Result+lChar;
  lLength:=0;
  lPos:=Pos('Content-Length:',Result);
  if lPos>0 then
    lLength:=StrToIntDef(Trim(Copy(Result,lPos+15,Pos(#13#10,Copy(Result,lPos,MaxInt))-16)),0);
  while (lLength>0) and (aSocket.Read(lChar,1)=1) do
    begin
    Result:=Result+lChar;
    Dec(lLength);
    end;
end;


procedure TTestHTTPServerKeepAlive.Send(aSocket: TInetSocket; const aData: String);

begin
  aSocket.WriteBuffer(aData[1],Length(aData));
end;


// Checks that the body of aResponse, without trailing line breaks, is aExpected
procedure TTestHTTPServerKeepAlive.CheckBody(const aName, aExpected, aResponse: String);

var
  lPos: Integer;
  lBody: String;

begin
  lPos:=Pos(#13#10#13#10,aResponse);
  if lPos>0 then
    lBody:=TrimRight(Copy(aResponse,lPos+4,MaxInt))
  else
    lBody:='(no response)';
  AssertEquals(aName+' is answered',aExpected,lBody);
end;


procedure TTestHTTPServerKeepAlive.CheckMode(aMode: TThreadMode; const aModeName: String);

var
  lSocket: TInetSocket;

begin
  StartServer(aMode);
  lSocket:=Connect;
  try
    Send(lSocket,GetRequest('/a')+GetRequest('/b')+GetRequest('/c'));
    CheckBody(aModeName+': first of three pipelined requests','r:/a:',ReadResponse(lSocket));
    CheckBody(aModeName+': second of three pipelined requests','r:/b:',ReadResponse(lSocket));
    CheckBody(aModeName+': third of three pipelined requests','r:/c:',ReadResponse(lSocket));
  finally
    lSocket.Free;
  end;
  lSocket:=Connect;
  try
    Send(lSocket,GetRequest('/one'));
    CheckBody(aModeName+': first request on a kept connection','r:/one:',ReadResponse(lSocket));
    Sleep(500);
    Send(lSocket,GetRequest('/two'));
    CheckBody(aModeName+': request 0.5 s after the first','r:/two:',ReadResponse(lSocket));
  finally
    lSocket.Free;
  end;
  lSocket:=Connect;
  try
    Send(lSocket,PostRequest('/post','hello')+GetRequest('/after'));
    CheckBody(aModeName+': POST followed by a GET in one write','r:/post:hello',ReadResponse(lSocket));
    CheckBody(aModeName+': GET after a POST in the same write','r:/after:',ReadResponse(lSocket));
  finally
    lSocket.Free;
  end;
  lSocket:=Connect;
  try
    Send(lSocket,PostRequest('/post','hello')+#13#10+GetRequest('/aftercrlf'));
    CheckBody(aModeName+': POST with a CRLF after the body','r:/post:hello',ReadResponse(lSocket));
    CheckBody(aModeName+': GET after a CRLF following a POST body','r:/aftercrlf:',ReadResponse(lSocket));
  finally
    lSocket.Free;
  end;
end;


// Frees the server while a client still holds a kept connection
procedure TTestHTTPServerKeepAlive.CheckDestroy(aMode: TThreadMode; const aModeName: String);

var
  lSocket: TInetSocket;
  lStop: TStopThread;
  lStart: QWord;

begin
  StartServer(aMode);
  lSocket:=Connect;
  try
    Send(lSocket,GetRequest('/kept'));
    CheckBody(aModeName+': request on the kept connection','r:/kept:',ReadResponse(lSocket));
    lStop:=TStopThread.Create(FThread);
    FThread:=nil;
    lStart:=GetTickCount64;
    while not lStop.Finished and (GetTickCount64-lStart<DestroyTimeoutMS) do
      Sleep(20);
    // A destroy that does not end keeps using lStop: leak it
    AssertTrue(aModeName+': the server is destroyed while a kept connection is open',lStop.Finished);
    lStop.Free;
  finally
    lSocket.Free;
  end;
end;


procedure TTestHTTPServerKeepAlive.TestDestroyThreadPoolWithKeptConnection;

begin
  CheckDestroy(tmThreadPool,'tmThreadPool');
end;


procedure TTestHTTPServerKeepAlive.TestDestroyPolledWithKeptConnection;

begin
  CheckDestroy(tmPolled,'tmPolled');
end;


procedure TTestHTTPServerKeepAlive.TestThreadMode;

begin
  CheckMode(tmThread,'tmThread');
end;


procedure TTestHTTPServerKeepAlive.TestThreadPoolMode;

begin
  CheckMode(tmThreadPool,'tmThreadPool');
end;


procedure TTestHTTPServerKeepAlive.TestPolledMode;

begin
  CheckMode(tmPolled,'tmPolled');
end;


initialization
  RegisterTest(TTestHTTPServerKeepAlive);
end.
