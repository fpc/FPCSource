{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    Tests for Http3.Server and Http3.Connection: an HTTP/3 test client talks to TFPHTTP3Handler over loopback.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit uth3server;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, httpdefs, fphttpserver, httproute, FpQuic.Buffers, FpQuic.OpenSSL,
  FpQuic.Connection, FpQuic.Endpoint, Http3.Consts, Http3.Frames, Http3.Qpack, Http3.Request, Http3.Server,
  uth3helpers;

type
  // Minimal HTTP/3 client for the tests.
  TH3TestClient = class
  public
    Client: TQuicClient;
    Connection: TQuicEndpointConnection;
    Streams: TFPList;
    constructor Create(aPort: Word; aCache: TQuicSessionCache = nil; aEarly: Boolean = False);
    destructor Destroy; override;
    // Opens a unidirectional stream starting with aType followed by aData.
    function OpenUni(aType: QWord; const aData: TBytes; aFinish: Boolean = False): TQuicStreamAdapter;
    // Opens a request stream, writes aData and finishes it when aFinish is set.
    function Send(const aData: TBytes; aFinish: Boolean = True): TQuicStreamAdapter;
    // Reads a stream to its end.
    function ReadAll(aStream: TQuicStreamAdapter): TBytes;
    // Waits for the server to close the connection and returns the error code; -1 on timeout.
    function WaitClosed: Int64;
    // Takes the next stream opened by the server.
    function AcceptServerStream: TQuicStreamAdapter;
  end;

  TStopThread = class(TThread)
  private
    FHandler: TFPHTTP3Handler;
  protected
    procedure Execute; override;
  public
    constructor Create(aHandler: TFPHTTP3Handler);
  end;

  TTestH3Server = class(TTestCase)
  private
    FWebServer: TFPHttpServer;
    FHandler: TFPHTTP3Handler;
    FErrors: Integer;
    FLastError: QWord;
    FSawEarly: Boolean;
    FTicketStored: Boolean;
    procedure HandleRequest(Sender: TObject; var aRequest: TFPHTTPConnectionRequest;
      var aResponse: TFPHTTPConnectionResponse);
    procedure HandleError(Sender: TObject; aError: QWord; const aMessage: String);
    procedure TicketStored(Sender: TObject; const aKey: String; var aTicket: TBytes);
    procedure StartHandler;
    function NewClient: TH3TestClient;
    function RequestBytes(const aMethod, aPath: RawByteString; const aBody: TBytes;
      const aExtra: TH3Fields = nil): TBytes;
    function Exchange(aClient: TH3TestClient; const aData: TBytes; out aFields: TH3Fields): TBytes;
    function Status(const aFields: TH3Fields): String;
    function ResetCode(aClient: TH3TestClient; const aData: TBytes): Int64;
    procedure ExpectConnectionError(const aControl: TBytes; aCode: QWord);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestGet;
    procedure TestPostBody;
    procedure TestHead;
    procedure TestLargeResponse;
    procedure TestConcurrentRequests;
    procedure TestUnknownFramesSkipped;
    procedure TestTrailers;
    procedure TestBodyTooLarge;
    procedure TestContentLengthMismatch;
    procedure TestMalformedRequest;
    procedure TestFieldSectionTooLarge;
    procedure TestFrameTooLarge;
    procedure TestRequestWithoutHeaders;
    procedure TestHandlerException;
    procedure TestHandlerFreesRequest;
    procedure TestClientResetsRequest;
    procedure TestRequestFrameErrors;
    procedure TestQpackError;
    procedure TestControlStream;
    procedure TestControlStreamErrors;
    procedure TestCriticalStreamClosed;
    procedure TestUniStreams;
    procedure TestQpackStreams;
    procedure TestEarlyData;
    procedure TestGoaway;
    procedure TestForcedShutdown;
    procedure TestClientCloseDuringRequest;
    procedure TestHandlerProperties;
    procedure TestCertificateData;
    procedure TestAltSvc;
  end;

implementation

const
  Timeout = 10000;
  LargeSize = 300000;

{ TH3TestClient }

constructor TH3TestClient.Create(aPort: Word; aCache: TQuicSessionCache; aEarly: Boolean);

var
  lTLS: TQuicTLSConfig;

begin
  lTLS:=Default(TQuicTLSConfig);
  lTLS.Alpn:=[H3_ALPN];
  lTLS.ServerName:='localhost';
  lTLS.EnableEarlyData:=aEarly;
  Client:=TQuicClient.Create(lTLS,QuicDefaultEndpointParams);
  Client.SessionCache:=aCache;
  Streams:=TFPList.Create;
  Connection:=Client.Connect('127.0.0.1',aPort,Timeout,aEarly);
  if Connection=nil then
    raise Exception.Create('HTTP/3 test connection failed');
end;


destructor TH3TestClient.Destroy;

var
  I: Integer;

begin
  for I:=0 to Streams.Count-1 do
    TQuicStreamAdapter(Streams[I]).Free;
  Streams.Free;
  Client.Free;
  inherited Destroy;
end;


function TH3TestClient.OpenUni(aType: QWord; const aData: TBytes; aFinish: Boolean): TQuicStreamAdapter;

var
  lData: TBytes;

begin
  Result:=Connection.OpenStream(False);
  Streams.Add(Result);
  lData:=Concat(H3EncodeVarInt(aType),aData);
  Result.WriteBuffer(lData[0],Length(lData));
  if aFinish then
    Result.Finish;
end;


function TH3TestClient.Send(const aData: TBytes; aFinish: Boolean): TQuicStreamAdapter;

begin
  Result:=Connection.OpenStream(True);
  Streams.Add(Result);
  Result.Timeout:=Timeout;
  if Length(aData)>0 then
    Result.WriteBuffer(aData[0],Length(aData));
  if aFinish then
    Result.Finish;
end;


function TH3TestClient.ReadAll(aStream: TQuicStreamAdapter): TBytes;

var
  lBuffer: array[0..65535] of Byte;
  lCount: Integer;

begin
  Result:=nil;
  repeat
    lCount:=aStream.Read(lBuffer[0],SizeOf(lBuffer));
    if lCount>0 then
      Result:=Concat(Result,QuicBytesOf(@lBuffer[0],lCount));
  until lCount=0;
end;


function TH3TestClient.WaitClosed: Int64;

var
  lEnd: QWord;

begin
  lEnd:=GetTickCount64+Timeout;
  while (Connection.State<qcsClosing) and (GetTickCount64<lEnd) do
    Client.WaitSignal;
  if Connection.State<qcsClosing then
    Exit(-1);
  Client.Lock;
  try
    Result:=Connection.Connection.CloseErrorCode;
  finally
    Client.Unlock;
  end;
end;


function TH3TestClient.AcceptServerStream: TQuicStreamAdapter;

begin
  Result:=Connection.AcceptStream(Timeout);
  if Result<>nil then
    begin
    Result.Timeout:=Timeout;
    Streams.Add(Result);
    end;
end;


{ TStopThread }

constructor TStopThread.Create(aHandler: TFPHTTP3Handler);

begin
  FHandler:=aHandler;
  inherited Create(False);
end;


procedure TStopThread.Execute;

begin
  FHandler.Active:=False;
end;


{ TTestH3Server }

procedure TTestH3Server.SetUp;

begin
  NeedOpenSSL;
  FErrors:=0;
  FLastError:=0;
  FSawEarly:=False;
  FTicketStored:=False;
  FWebServer:=TFPHttpServer.Create(nil);
  FWebServer.OnRequest:=@HandleRequest;
  FWebServer.CertificateData.Certificate.FileName:=TestDataDir+'server.crt';
  FWebServer.CertificateData.PrivateKey.FileName:=TestDataDir+'server.key';
  FHandler:=TFPHTTP3Handler.Create(nil);
  FHandler.WebServer:=FWebServer;
  FHandler.Address:='127.0.0.1';
  FHandler.Port:=0;
  FHandler.AdvertiseAltSvc:=False;
  FHandler.OnError:=@HandleError;
end;


procedure TTestH3Server.TearDown;

begin
  FHandler.Free;
  FWebServer.Free;
end;


procedure TTestH3Server.HandleRequest(Sender: TObject; var aRequest: TFPHTTPConnectionRequest;
  var aResponse: TFPHTTPConnectionResponse);

var
  lStream: TBytesStream;
  lData: TBytes;
  I: Integer;

begin
  aResponse.ContentType:='text/plain';
  if aRequest.PathInfo='/raise' then
    raise Exception.Create('Handler failure');
  if aRequest.PathInfo='/freed' then
    begin
    aResponse.Content:='freed';
    aResponse.SendContent;
    FreeAndNil(aResponse);
    FreeAndNil(aRequest);
    Exit;
    end;
  if aRequest.PathInfo='/slow' then
    Sleep(600);
  if aRequest.PathInfo='/early' then
    FSawEarly:=aRequest.IsEarlyData;
  if aRequest.PathInfo='/large' then
    begin
    lData:=nil;
    SetLength(lData,LargeSize);
    for I:=0 to LargeSize-1 do
      lData[I]:=I and $FF;
    lStream:=TBytesStream.Create(lData);
    aResponse.ContentStream:=lStream;
    aResponse.FreeContentStream:=True;
    Exit;
    end;
  aResponse.Content:=aRequest.Method+' '+aRequest.URL+' '+aRequest.Content;
end;


procedure TTestH3Server.HandleError(Sender: TObject; aError: QWord; const aMessage: String);

begin
  InterLockedIncrement(FErrors);
  FLastError:=aError;
end;


procedure TTestH3Server.TicketStored(Sender: TObject; const aKey: String; var aTicket: TBytes);

begin
  FTicketStored:=True;
end;


procedure TTestH3Server.StartHandler;

begin
  FHandler.Active:=True;
end;


function TTestH3Server.NewClient: TH3TestClient;

begin
  if not FHandler.Active then
    StartHandler;
  Result:=TH3TestClient.Create(FHandler.ListenPort);
end;


function TTestH3Server.RequestBytes(const aMethod, aPath: RawByteString; const aBody: TBytes;
  const aExtra: TH3Fields): TBytes;

var
  lFields: TH3Fields;

begin
  lFields:=Concat([H3Field(':method',aMethod),H3Field(':scheme','https'),H3Field(':authority','localhost'),
    H3Field(':path',aPath)],aExtra);
  Result:=H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection(lFields));
  if Length(aBody)>0 then
    Result:=Concat(Result,H3EncodeFrame(H3_FRAME_DATA,aBody));
end;


function TTestH3Server.Exchange(aClient: TH3TestClient; const aData: TBytes; out aFields: TH3Fields): TBytes;

var
  lBuffer: TBytes;
  lFrame: TH3Frame;

begin
  aFields:=nil;
  Result:=nil;
  lBuffer:=aClient.ReadAll(aClient.Send(aData));
  while H3TakeFrame(lBuffer,lFrame,High(QWord)) do
    if lFrame.FrameType=H3_FRAME_HEADERS then
      aFields:=QpackDecodeFieldSection(lFrame.Payload,High(QWord))
    else
      Result:=Concat(Result,lFrame.Payload);
  AssertEquals('Response fully parsed: '+QuicBytesToHex(lBuffer),0,Length(lBuffer));
end;


function TTestH3Server.Status(const aFields: TH3Fields): String;

var
  lField: TH3Field;

begin
  Result:='';
  for lField in aFields do
    if lField.Name=':status' then
      Result:=lField.Value;
end;


function TTestH3Server.ResetCode(aClient: TH3TestClient; const aData: TBytes): Int64;

var
  lMessage: String;

begin
  Result:=-1;
  try
    aClient.ReadAll(aClient.Send(aData));
  except
    on E: EQuicStreamError do
      begin
      lMessage:=E.Message;
      Result:=StrToInt64Def(Copy(lMessage,LastDelimiter(' ',lMessage)+1,20),-1);
      if Result<0 then
        Fail('Unexpected stream error: '+lMessage);
      end;
  end;
end;


procedure TTestH3Server.ExpectConnectionError(const aControl: TBytes; aCode: QWord);

var
  lClient: TH3TestClient;

begin
  lClient:=NewClient;
  try
    lClient.OpenUni(H3_STREAM_CONTROL,aControl);
    AssertEquals('Connection error',Int64(aCode),lClient.WaitClosed);
  finally
    lClient.Free;
  end;
end;


function SettingsFrame: TBytes;

begin
  Result:=H3EncodeFrame(H3_FRAME_SETTINGS,H3EncodeSettings(H3DefaultSettings));
end;


procedure TTestH3Server.TestGet;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;
  lBody: TBytes;
  lField: TH3Field;
  lType: Boolean;

begin
  lClient:=NewClient;
  try
    lClient.OpenUni(H3_STREAM_CONTROL,SettingsFrame);
    lBody:=Exchange(lClient,RequestBytes('GET','/hello?x=1',nil),lFields);
    AssertEquals('Status','200',Status(lFields));
    AssertEquals('Body','GET /hello?x=1',TrimRight(TEncoding.UTF8.GetString(lBody)));
    lType:=False;
    for lField in lFields do
      lType:=lType or ((lField.Name='content-type') and (lField.Value='text/plain'));
    AssertTrue('Content type sent',lType);
    AssertEquals('One connection',1,FHandler.ConnectionCount);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestPostBody;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;
  lBody: TBytes;

begin
  lClient:=NewClient;
  try
    lBody:=Exchange(lClient,Concat(RequestBytes('POST','/form',TEncoding.UTF8.GetBytes('hello'),
      [H3Field('content-length','5')]),H3EncodeFrame(H3_FRAME_DATA,nil)),lFields);
    AssertEquals('Status','200',Status(lFields));
    AssertEquals('Echoed body','POST /form hello',TrimRight(TEncoding.UTF8.GetString(lBody)));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestHead;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;

begin
  lClient:=NewClient;
  try
    AssertEquals('No body',0,Length(Exchange(lClient,RequestBytes('HEAD','/',nil),lFields)));
    AssertEquals('Status','200',Status(lFields));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestLargeResponse;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;
  lBody: TBytes;
  I: Integer;

begin
  lClient:=NewClient;
  try
    lBody:=Exchange(lClient,RequestBytes('GET','/large',nil),lFields);
    AssertEquals('Size',LargeSize,Length(lBody));
    for I:=0 to LargeSize-1 do
      if lBody[I]<>(I and $FF) then
        Fail('Content differs at '+IntToStr(I));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestConcurrentRequests;

var
  lClient: TH3TestClient;
  lStreams: array[0..4] of TQuicStreamAdapter;
  lBuffer: TBytes;
  lFrame: TH3Frame;
  I: Integer;

begin
  lClient:=NewClient;
  try
    for I:=0 to High(lStreams) do
      lStreams[I]:=lClient.Send(RequestBytes('GET','/n'+IntToStr(I),nil));
    for I:=0 to High(lStreams) do
      begin
      lBuffer:=lClient.ReadAll(lStreams[I]);
      AssertTrue('HEADERS',H3TakeFrame(lBuffer,lFrame,High(QWord)));
      AssertTrue('DATA',H3TakeFrame(lBuffer,lFrame,High(QWord)));
      AssertEquals('Body of request '+IntToStr(I),'GET /n'+IntToStr(I),
        TrimRight(TEncoding.UTF8.GetString(lFrame.Payload)));
      end;
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestUnknownFramesSkipped;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;

begin
  lClient:=NewClient;
  try
    Exchange(lClient,Concat(H3EncodeFrame($21,QuicHexToBytes('0102')),RequestBytes('GET','/',nil)),lFields);
    AssertEquals('Status','200',Status(lFields));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestTrailers;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;
  lBody: TBytes;

begin
  lClient:=NewClient;
  try
    lBody:=Exchange(lClient,Concat(RequestBytes('POST','/t',TEncoding.UTF8.GetBytes('ab')),
      H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection([H3Field('x-checksum','1')]))),lFields);
    AssertEquals('Trailers ignored','POST /t ab',TrimRight(TEncoding.UTF8.GetString(lBody)));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestBodyTooLarge;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;

begin
  FHandler.MaxBodySize:=10;
  lClient:=NewClient;
  try
    Exchange(lClient,Concat(RequestBytes('POST','/big',TEncoding.UTF8.GetBytes('0123456789A')),
      H3EncodeFrame(H3_FRAME_DATA,TEncoding.UTF8.GetBytes('B'))),lFields);
    AssertEquals('Payload too large','413',Status(lFields));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestContentLengthMismatch;

var
  lClient: TH3TestClient;

begin
  lClient:=NewClient;
  try
    AssertEquals('H3_MESSAGE_ERROR',H3_MESSAGE_ERROR,ResetCode(lClient,RequestBytes('POST','/',
      TEncoding.UTF8.GetBytes('abc'),[H3Field('content-length','5')])));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestMalformedRequest;

var
  lClient: TH3TestClient;

begin
  lClient:=NewClient;
  try
    AssertEquals('Missing :path',H3_MESSAGE_ERROR,ResetCode(lClient,H3EncodeFrame(H3_FRAME_HEADERS,
      QpackEncodeFieldSection([H3Field(':method','GET'),H3Field(':scheme','https')]))));
    AssertTrue('Error reported',FErrors>0);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestFieldSectionTooLarge;

var
  lClient: TH3TestClient;

begin
  FHandler.MaxFieldSectionSize:=100;
  FHandler.MaxBodySize:=1000;
  lClient:=NewClient;
  try
    AssertEquals('H3_EXCESSIVE_LOAD',H3_EXCESSIVE_LOAD,ResetCode(lClient,RequestBytes('GET','/',nil,
      [H3Field('x-big',StringOfChar('a',90))])));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestFrameTooLarge;

var
  lClient: TH3TestClient;
  lData: TBytes;

begin
  FHandler.MaxBodySize:=100;
  FHandler.MaxFieldSectionSize:=100;
  lClient:=NewClient;
  try
    lData:=nil;
    SetLength(lData,200);
    AssertEquals('H3_EXCESSIVE_LOAD',H3_EXCESSIVE_LOAD,ResetCode(lClient,RequestBytes('POST','/',lData)));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestRequestWithoutHeaders;

var
  lClient: TH3TestClient;

begin
  lClient:=NewClient;
  try
    AssertEquals('H3_REQUEST_INCOMPLETE',H3_REQUEST_INCOMPLETE,ResetCode(lClient,H3EncodeFrame($21,nil)));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestHandlerException;

var
  lClient: TH3TestClient;

begin
  lClient:=NewClient;
  try
    AssertEquals('H3_INTERNAL_ERROR',H3_INTERNAL_ERROR,ResetCode(lClient,RequestBytes('GET','/raise',nil)));
    AssertEquals('Error reported',H3_INTERNAL_ERROR,FLastError);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestHandlerFreesRequest;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;

begin
  lClient:=NewClient;
  try
    AssertEquals('Body','freed',TrimRight(TEncoding.UTF8.GetString(Exchange(lClient,RequestBytes('GET','/freed',nil),
      lFields))));
    AssertEquals('No error',0,FErrors);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestClientResetsRequest;

var
  lClient: TH3TestClient;
  lStream: TQuicStreamAdapter;
  lFields: TH3Fields;

begin
  lClient:=NewClient;
  try
    lStream:=lClient.Send(Copy(RequestBytes('GET','/',nil),0,3),False);
    Sleep(100);
    lStream.Reset(H3_REQUEST_CANCELLED);
    Sleep(100);
    Exchange(lClient,RequestBytes('GET','/after',nil),lFields);
    AssertEquals('Connection still usable','200',Status(lFields));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestRequestFrameErrors;

var
  lClient: TH3TestClient;
  lTrailed: TBytes;
  lCases: array of TBytes;
  I: Integer;

begin
  lTrailed:=Concat(RequestBytes('GET','/',nil),H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection([])));
  lCases:=[H3EncodeFrame(H3_FRAME_DATA,QuicHexToBytes('00')),
           Concat(lTrailed,H3EncodeFrame(H3_FRAME_DATA,QuicHexToBytes('00'))),
           Concat(lTrailed,H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection([]))),
           Concat(RequestBytes('GET','/',nil),H3EncodeFrame(H3_FRAME_SETTINGS,nil))];
  for I:=0 to High(lCases) do
    begin
    lClient:=NewClient;
    try
      lClient.Send(lCases[I]);
      AssertEquals('H3_FRAME_UNEXPECTED',H3_FRAME_UNEXPECTED,lClient.WaitClosed);
    finally
      lClient.Free;
    end;
    end;
end;


procedure TTestH3Server.TestQpackError;

var
  lClient: TH3TestClient;

begin
  lClient:=NewClient;
  try
    lClient.Send(H3EncodeFrame(H3_FRAME_HEADERS,QuicHexToBytes('0100')));
    AssertEquals('QPACK_DECOMPRESSION_FAILED',QPACK_DECOMPRESSION_FAILED,lClient.WaitClosed);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestControlStream;

var
  lClient: TH3TestClient;
  lStream: TQuicStreamAdapter;
  lBuffer, lControl: TBytes;
  lType: QWord;
  lFrame: TH3Frame;
  lFields: TH3Fields;
  lCount: Integer;
  lChunk: array[0..1023] of Byte;

begin
  lClient:=NewClient;
  try
    lControl:=Concat(SettingsFrame,H3EncodeFrame(H3_FRAME_MAX_PUSH_ID,H3EncodeVarInt(0)),
      H3EncodeFrame(H3_FRAME_CANCEL_PUSH,H3EncodeVarInt(0)),H3EncodeFrame($21,nil),
      H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(0)));
    lClient.OpenUni(H3_STREAM_CONTROL,lControl);
    Exchange(lClient,RequestBytes('GET','/',nil),lFields);
    AssertEquals('Status','200',Status(lFields));
    lStream:=lClient.AcceptServerStream;
    AssertNotNull('Server control stream',lStream);
    lBuffer:=nil;
    repeat
      lCount:=lStream.Read(lChunk[0],SizeOf(lChunk));
      lBuffer:=Concat(lBuffer,QuicBytesOf(@lChunk[0],lCount));
    until (Length(lBuffer)>=2) or (lCount=0);
    AssertTrue('Stream type',H3TakeVarInt(lBuffer,lType));
    AssertEquals('Control stream',H3_STREAM_CONTROL,lType);
    while not H3TakeFrame(lBuffer,lFrame,1000) do
      begin
      lCount:=lStream.Read(lChunk[0],SizeOf(lChunk));
      lBuffer:=Concat(lBuffer,QuicBytesOf(@lChunk[0],lCount));
      end;
    AssertEquals('SETTINGS first',H3_FRAME_SETTINGS,lFrame.FrameType);
    AssertEquals('No dynamic table',0,H3DecodeSettings(lFrame.Payload).QpackMaxTableCapacity);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestControlStreamErrors;

begin
  ExpectConnectionError(H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(0)),H3_MISSING_SETTINGS);
  ExpectConnectionError(Concat(SettingsFrame,SettingsFrame),H3_FRAME_UNEXPECTED);
  ExpectConnectionError(Concat(SettingsFrame,H3EncodeFrame(H3_FRAME_DATA,nil)),H3_FRAME_UNEXPECTED);
  ExpectConnectionError(Concat(SettingsFrame,H3EncodeFrame($02,nil)),H3_FRAME_UNEXPECTED);
  ExpectConnectionError(Concat(SettingsFrame,H3EncodeFrame(H3_FRAME_GOAWAY,nil)),H3_FRAME_ERROR);
  ExpectConnectionError(H3EncodeFrame(H3_FRAME_SETTINGS,QuicHexToBytes('0200')),H3_SETTINGS_ERROR);
end;


procedure TTestH3Server.TestCriticalStreamClosed;

var
  lClient: TH3TestClient;
  lStream: TQuicStreamAdapter;

begin
  lClient:=NewClient;
  try
    lClient.OpenUni(H3_STREAM_CONTROL,SettingsFrame,True);
    AssertEquals('Control stream finished',H3_CLOSED_CRITICAL_STREAM,lClient.WaitClosed);
  finally
    lClient.Free;
  end;
  lClient:=NewClient;
  try
    lStream:=lClient.OpenUni(H3_STREAM_QPACK_ENCODER,nil);
    Sleep(100);
    lStream.Reset(H3_NO_ERROR);
    AssertEquals('Encoder stream reset',H3_CLOSED_CRITICAL_STREAM,lClient.WaitClosed);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestUniStreams;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;
  lType: QWord;

begin
  lClient:=NewClient;
  try
    lClient.OpenUni($21,QuicHexToBytes('010203'),True);
    lClient.Streams.Add(lClient.Connection.OpenStream(False));
    TQuicStreamAdapter(lClient.Streams.Last).Finish;
    Exchange(lClient,RequestBytes('GET','/',nil),lFields);
    AssertEquals('Unknown stream types ignored','200',Status(lFields));
  finally
    lClient.Free;
  end;
  for lType in [H3_STREAM_CONTROL,H3_STREAM_QPACK_ENCODER,H3_STREAM_QPACK_DECODER] do
    begin
    lClient:=NewClient;
    try
      lClient.OpenUni(lType,nil);
      lClient.OpenUni(lType,nil);
      AssertEquals('Second stream of a type',H3_STREAM_CREATION_ERROR,lClient.WaitClosed);
    finally
      lClient.Free;
    end;
    end;
  lClient:=NewClient;
  try
    lClient.OpenUni(H3_STREAM_PUSH,nil);
    AssertEquals('Push stream',H3_STREAM_CREATION_ERROR,lClient.WaitClosed);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestQpackStreams;

var
  lClient: TH3TestClient;
  lFields: TH3Fields;

begin
  lClient:=NewClient;
  try
    lClient.OpenUni(H3_STREAM_QPACK_ENCODER,QuicHexToBytes('20'));
    lClient.OpenUni(H3_STREAM_QPACK_DECODER,QuicHexToBytes('01'));
    Exchange(lClient,RequestBytes('GET','/',nil),lFields);
    AssertEquals('Capacity 0 and decoder data accepted','200',Status(lFields));
  finally
    lClient.Free;
  end;
  lClient:=NewClient;
  try
    lClient.OpenUni(H3_STREAM_QPACK_ENCODER,QuicHexToBytes('3f01'));
    AssertEquals('Dynamic table instruction',QPACK_ENCODER_STREAM_ERROR,lClient.WaitClosed);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestEarlyData;

var
  lCache: TQuicSessionCache;
  lClient: TH3TestClient;
  lFields: TH3Fields;
  lEnd: QWord;

begin
  FHandler.EnableEarlyData:=True;
  StartHandler;
  lCache:=TQuicSessionCache.Create;
  try
    lCache.OnStore:=@TicketStored;
    lClient:=TH3TestClient.Create(FHandler.ListenPort,lCache,True);
    try
      Exchange(lClient,RequestBytes('GET','/',nil),lFields);
      lEnd:=GetTickCount64+Timeout;
      while not FTicketStored and (GetTickCount64<lEnd) do
        Sleep(10);
      AssertTrue('Ticket',FTicketStored);
    finally
      lClient.Free;
    end;
    FTicketStored:=False;
    lClient:=TH3TestClient.Create(FHandler.ListenPort,lCache,True);
    try
      Exchange(lClient,RequestBytes('GET','/early',nil),lFields);
      AssertEquals('Safe method served','200',Status(lFields));
      AssertTrue('Request marked as early data',FSawEarly);
      lEnd:=GetTickCount64+Timeout;
      while not FTicketStored and (GetTickCount64<lEnd) do
        Sleep(10);
      AssertTrue('New ticket',FTicketStored);
    finally
      lClient.Free;
    end;
    lClient:=TH3TestClient.Create(FHandler.ListenPort,lCache,True);
    try
      Exchange(lClient,RequestBytes('POST','/early',TEncoding.UTF8.GetBytes('x')),lFields);
      AssertEquals('Unsafe method in 0-RTT','425',Status(lFields));
    finally
      lClient.Free;
    end;
  finally
    lCache.Free;
  end;
end;


procedure TTestH3Server.TestGoaway;

var
  lClient: TH3TestClient;
  lSlow, lPartial, lControl: TQuicStreamAdapter;
  lStop: TStopThread;
  lBuffer: TBytes;
  lFrame: TH3Frame;
  lChunk: array[0..1023] of Byte;
  lCount: Integer;
  lType: QWord;
  lGoaway: Boolean;

begin
  lClient:=NewClient;
  try
    lSlow:=lClient.Send(RequestBytes('GET','/slow',nil));
    lPartial:=lClient.Send(RequestBytes('GET','/large',nil),False);
    lControl:=lClient.AcceptServerStream;
    Sleep(100);
    lStop:=TStopThread.Create(FHandler);
    try
      lBuffer:=nil;
      lGoaway:=False;
      repeat
        lCount:=lControl.Read(lChunk[0],SizeOf(lChunk));
        lBuffer:=Concat(lBuffer,QuicBytesOf(@lChunk[0],lCount));
        if (Length(lBuffer)>0) and (lBuffer[0]=H3_STREAM_CONTROL) then
          H3TakeVarInt(lBuffer,lType);
        while H3TakeFrame(lBuffer,lFrame,1000) do
          lGoaway:=lGoaway or (lFrame.FrameType=H3_FRAME_GOAWAY);
      until lGoaway or (lCount=0);
      AssertTrue('GOAWAY received',lGoaway);
      AssertEquals('Request after GOAWAY',H3_REQUEST_REJECTED,ResetCode(lClient,RequestBytes('GET','/',nil)));
      lPartial.Finish;
      AssertTrue('Request started before GOAWAY served',Length(lClient.ReadAll(lPartial))>0);
      AssertTrue('Slow request finished',Length(lClient.ReadAll(lSlow))>0);
      lStop.WaitFor;
    finally
      lStop.Free;
    end;
    AssertFalse('Handler stopped',FHandler.Active);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestForcedShutdown;

var
  lClient: TH3TestClient;

begin
  FHandler.ShutdownTimeout:=100;
  lClient:=NewClient;
  try
    lClient.Send(RequestBytes('GET','/slow',nil));
    Sleep(100);
    FHandler.Active:=False;
    AssertEquals('Closed with H3_NO_ERROR',H3_NO_ERROR,lClient.WaitClosed);
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestClientCloseDuringRequest;

var
  lClient: TH3TestClient;
  lEnd: QWord;

begin
  lClient:=NewClient;
  try
    lClient.Send(RequestBytes('GET','/slow',nil));
    Sleep(100);
    lClient.Connection.Close(0,'bye');
  finally
    lClient.Free;
  end;
  lEnd:=GetTickCount64+Timeout;
  while (FHandler.ConnectionCount>0) and (GetTickCount64<lEnd) do
    Sleep(20);
  AssertEquals('Connection reaped',0,FHandler.ConnectionCount);
end;


procedure TTestH3Server.TestHandlerProperties;

var
  lHandler: TFPHTTP3Handler;
  lServer: TFPHttpServer;

begin
  AssertEquals('No port while inactive',0,FHandler.ListenPort);
  lServer:=TFPHttpServer.Create(nil);
  try
    FHandler.WebServer:=lServer;
    AssertSame('Other server',lServer,FHandler.WebServer);
  finally
    FHandler.WebServer:=FWebServer;
    lServer.Free;
  end;
  FHandler.WebServer:=FWebServer;
  StartHandler;
  FHandler.Active:=True;
  AssertTrue('Port while active',FHandler.ListenPort>0);
  try
    FHandler.WebServer:=nil;
    Fail('Changing WebServer while active');
  except
    on EHTTP3Handler do
      ;
  end;
  lHandler:=TFPHTTP3Handler.Create(nil);
  try
    try
      lHandler.Active:=True;
      Fail('No WebServer');
    except
      on EHTTP3Handler do
        ;
    end;
    lServer:=TFPHttpServer.Create(nil);
    lHandler.WebServer:=lServer;
    try
      lHandler.Active:=True;
      Fail('No certificate');
    except
      on EHTTP3Handler do
        ;
    end;
    lServer.CertificateData.Certificate.FileName:=TestDataDir+'server.crt';
    lServer.CertificateData.PrivateKey.FileName:=TestDataDir+'server.key';
    lHandler.Address:='not-an-address';
    try
      lHandler.Active:=True;
      Fail('Invalid address');
    except
      on Exception do
        ;
    end;
    AssertFalse('Still inactive',lHandler.Active);
    lHandler.Address:='127.0.0.1';
    lHandler.Port:=0;
    lHandler.Active:=True;
    lServer.Free;
    AssertFalse('Freeing the WebServer stops the handler',lHandler.Active);
    AssertNull('WebServer cleared',lHandler.WebServer);
    lHandler.WebServer:=nil;
  finally
    lHandler.Free;
  end;
end;


procedure TTestH3Server.TestCertificateData;

var
  lFile: TFileStream;
  lData: TBytes;
  lClient: TH3TestClient;
  lFields: TH3Fields;

begin
  lFile:=TFileStream.Create(TestDataDir+'server.crt',fmOpenRead);
  try
    lData:=nil;
    SetLength(lData,lFile.Size);
    lFile.ReadBuffer(lData[0],lFile.Size);
  finally
    lFile.Free;
  end;
  FWebServer.CertificateData.Certificate.FileName:='';
  FWebServer.CertificateData.Certificate.Value:=lData;
  lClient:=NewClient;
  try
    Exchange(lClient,RequestBytes('GET','/',nil),lFields);
    AssertEquals('Certificate from memory','200',Status(lFields));
  finally
    lClient.Free;
  end;
end;


procedure TTestH3Server.TestAltSvc;

var
  lRequest: TFPHTTPConnectionRequest;
  lResponse: TFPHTTPConnectionResponse;

begin
  FHandler.AdvertiseAltSvc:=True;
  FHandler.AltSvcMaxAge:=60;
  StartHandler;
  lRequest:=TFPHTTPConnectionRequest.Create;
  lResponse:=TFPHTTPConnectionResponse.Create(lRequest);
  try
    lRequest.HttpVersion:='1.1';
    try
      HTTPRouter.RouteRequest(lRequest,lResponse);
    except
      on EHTTPRoute do
        ;
    end;
    AssertEquals('Alt-Svc for HTTP/1.1',Format('h3=":%d"; ma=60',[FHandler.ListenPort]),
      lResponse.GetCustomHeader('Alt-Svc'));
    lResponse.SetCustomHeader('Alt-Svc','');
    lRequest.HttpVersion:='3';
    try
      HTTPRouter.RouteRequest(lRequest,lResponse);
    except
      on EHTTPRoute do
        ;
    end;
    AssertEquals('No Alt-Svc for HTTP/3','',lResponse.GetCustomHeader('Alt-Svc'));
  finally
    lResponse.Free;
    lRequest.Free;
  end;
  FHandler.Active:=False;
  lRequest:=TFPHTTPConnectionRequest.Create;
  lResponse:=TFPHTTPConnectionResponse.Create(lRequest);
  try
    lRequest.HttpVersion:='1.1';
    try
      HTTPRouter.RouteRequest(lRequest,lResponse);
    except
      on EHTTPRoute do
        ;
    end;
    AssertEquals('Interceptor removed','',lResponse.GetCustomHeader('Alt-Svc'));
  finally
    lResponse.Free;
    lRequest.Free;
  end;
end;


initialization
  RegisterTest(TTestH3Server);
end.
