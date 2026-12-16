{ Tests TFPHTTPClient against a raw local server that closes the connection before or after the end of the content. }
unit tchttpclienttruncated;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, ssockets, fphttpclient;

type

  { TRawServerThread }

  TRawServerThread = class(TThread)
  private
    FServer: TInetServer;
    FResponse: AnsiString;
    FDone: Boolean;
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Create a suspended thread with a server on 127.0.0.1:aPort
    constructor Create(aPort: Word);
    destructor Destroy; override;
    // Stop accepting connections
    procedure Stop;
    // Bytes sent for each request, after which the connection is closed
    property Response: AnsiString read FResponse write FResponse;
    // True when the accept loop has ended
    property Done: Boolean read FDone;
  end;

  { TTestHTTPClientTruncated }

  TTestHTTPClientTruncated = class(TTestCase)
  private
    FThread: TRawServerThread;
    FClient: TFPHTTPClient;
    FPort: Word;
    function URL: String;
    procedure WaitServerReady;
    function Fetch(const aResponse: AnsiString): String;
    procedure CheckIncomplete(const aResponse, aMessagePart: AnsiString; const aWhat: String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestContentLengthComplete;
    procedure TestContentLengthTruncatedRaises;
    procedure TestNoContentLengthReadsToClose;
    procedure TestChunkedComplete;
    procedure TestChunkedTruncatedInChunkRaises;
    procedure TestChunkedTruncatedInSizeLineRaises;
    procedure TestChunkedMissingLastChunkRaises;
    procedure TestNotModifiedIgnoresContentLength;
  end;

implementation

uses
  Sockets;

const
  cStartTimeoutMS = 5000;
  cReadyResponse = 'HTTP/1.1 200 OK'#13#10'Content-Length: 5'#13#10'Connection: close'#13#10#13#10'ready';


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


{ TRawServerThread }

constructor TRawServerThread.Create(aPort: Word);

begin
  inherited Create(True);
  FServer:=TInetServer.Create('127.0.0.1', aPort);
  FServer.ReuseAddress:=True;
  FServer.OnConnect:=@DoConnect;
  FResponse:=cReadyResponse;
end;


destructor TRawServerThread.Destroy;

begin
  FServer.Free;
  inherited Destroy;
end;


procedure TRawServerThread.Stop;

begin
  FServer.StopAccepting(True);
end;


procedure TRawServerThread.DoConnect(Sender: TObject; aData: TSocketStream);

var
  lRequest, lChunk: AnsiString;
  lBuf: array[0..1023] of AnsiChar;
  lRead: Integer;
  lResponse: AnsiString;

begin
  try
    lRequest:='';
    repeat
      lRead:=aData.Read(lBuf[0], SizeOf(lBuf));
      if lRead>0 then
        begin
        SetString(lChunk, PAnsiChar(@lBuf[0]), lRead);
        lRequest:=lRequest+lChunk;
        end;
    until (lRead<=0) or (Pos(#13#10#13#10, lRequest)>0);
    lResponse:=FResponse;
    if (lRead>0) and (lResponse<>'') then
      aData.WriteBuffer(lResponse[1], Length(lResponse));
  finally
    aData.Free;
  end;
end;


procedure TRawServerThread.Execute;

begin
  try
    FServer.StartAccepting;
  except
    on Exception do ;
  end;
  FDone:=True;
end;


{ TTestHTTPClientTruncated }

procedure TTestHTTPClientTruncated.SetUp;

begin
  FPort:=FreePort;
  AssertTrue('a free port was found', FPort<>0);
  FThread:=TRawServerThread.Create(FPort);
  FThread.Start;
  FClient:=TFPHTTPClient.Create(nil);
  FClient.IOTimeout:=5000;
  FClient.ConnectTimeout:=2000;
  WaitServerReady;
end;


procedure TTestHTTPClientTruncated.TearDown;

var
  lStart: QWord;

begin
  FreeAndNil(FClient);
  FThread.Stop;
  lStart:=GetTickCount64;
  while not FThread.Done and (GetTickCount64-lStart<cStartTimeoutMS) do
    Sleep(10);
  if FThread.Done then
    FreeAndNil(FThread);
end;


function TTestHTTPClientTruncated.URL: String;

begin
  Result:=Format('http://127.0.0.1:%d/data', [FPort]);
end;


procedure TTestHTTPClientTruncated.WaitServerReady;

var
  lStart: QWord;
  lReply: String;

begin
  lStart:=GetTickCount64;
  lReply:='';
  repeat
    try
      lReply:=FClient.Get(URL);
    except
      on Exception do
        Sleep(20);
    end;
  until (lReply<>'') or (GetTickCount64-lStart>cStartTimeoutMS);
  AssertEquals('server answers', 'ready', lReply);
end;


function TTestHTTPClientTruncated.Fetch(const aResponse: AnsiString): String;

var
  lStream: TStringStream;

begin
  FThread.Response:=aResponse;
  lStream:=TStringStream.Create('');
  try
    FClient.HTTPMethod('GET', URL, lStream, [200, 304]);
    Result:=lStream.DataString;
  finally
    lStream.Free;
  end;
end;


procedure TTestHTTPClientTruncated.CheckIncomplete(const aResponse, aMessagePart: AnsiString; const aWhat: String);

var
  lRaised: Boolean;
  lMessage: String;

begin
  lRaised:=False;
  lMessage:='';
  try
    Fetch(aResponse);
  except
    on E: EHTTPClientSocketRead do
      begin
      lRaised:=True;
      lMessage:=E.Message;
      end;
  end;
  AssertTrue(aWhat+' raises EHTTPClientSocketRead', lRaised);
  AssertTrue(aWhat+': message "'+lMessage+'" contains "'+aMessagePart+'"', Pos(aMessagePart, lMessage)>0);
end;


procedure TTestHTTPClientTruncated.TestContentLengthComplete;

begin
  AssertEquals('complete body with Content-Length', 'partial12345',
    Fetch('HTTP/1.1 200 OK'#13#10'Content-Length: 12'#13#10#13#10'partial12345'));
end;


procedure TTestHTTPClientTruncated.TestContentLengthTruncatedRaises;

begin
  CheckIncomplete('HTTP/1.1 200 OK'#13#10'Content-Length: 12'#13#10#13#10'partial', '7 of 12',
    'a close after 7 of 12 declared bytes');
end;


procedure TTestHTTPClientTruncated.TestNoContentLengthReadsToClose;

begin
  AssertEquals('body without Content-Length ends at the close', 'partial',
    Fetch('HTTP/1.1 200 OK'#13#10'Connection: close'#13#10#13#10'partial'));
end;


procedure TTestHTTPClientTruncated.TestChunkedComplete;

begin
  AssertEquals('complete chunked body', 'hello world',
    Fetch('HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10'5'#13#10'hello'#13#10'6'#13#10' world'#13#10'0'#13#10#13#10));
end;


procedure TTestHTTPClientTruncated.TestChunkedTruncatedInChunkRaises;

begin
  CheckIncomplete('HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10'10'#13#10'partial', 'chunked',
    'a close inside a chunk');
end;


procedure TTestHTTPClientTruncated.TestChunkedTruncatedInSizeLineRaises;

begin
  CheckIncomplete('HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10'5'#13#10'hello'#13#10'1', 'chunked',
    'a close inside a chunk size line');
end;


procedure TTestHTTPClientTruncated.TestChunkedMissingLastChunkRaises;

begin
  CheckIncomplete('HTTP/1.1 200 OK'#13#10'Transfer-Encoding: chunked'#13#10#13#10'5'#13#10'hello'#13#10, 'chunked',
    'a close before the terminating chunk');
end;


procedure TTestHTTPClientTruncated.TestNotModifiedIgnoresContentLength;

begin
  AssertEquals('304 response has no content, whatever Content-Length says', '',
    Fetch('HTTP/1.1 304 Not Modified'#13#10'Content-Length: 100'#13#10#13#10));
end;


initialization
  RegisterTest(TTestHTTPClientTruncated);
end.
