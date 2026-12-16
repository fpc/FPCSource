{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    Tests for Http3.Client against a scripted QUIC server sending crafted HTTP/3 responses, and for its helpers.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit uth3clientscript;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, DateUtils, fpcunit, testregistry, fphttpclient, FpQuic.Buffers, FpQuic.OpenSSL,
  FpQuic.Connection, FpQuic.Endpoint, FpQuic.TransportParams, Http3.Consts, Http3.Frames, Http3.Qpack, Http3.Client,
  uth3helpers;

type
  // QUIC server answering request number N with Responses[N] or resetting it with ResetCodes[N].
  TScriptServer = class(TThread)
  private
    FServer: TQuicServer;
    FConnections: TFPList;
    FStreams: TFPList;
    FNext: Integer;
    FCloseCode: Int64;
    FClosed: Boolean;
  protected
    procedure Execute; override;
    procedure Serve(aConnection: TQuicEndpointConnection);
  public
    // Bytes of a unidirectional stream opened at once on every connection; nil for none.
    Control: TBytes;
    // Opens a bidirectional stream from the server on every connection.
    OpenBidi: Boolean;
    // Closes every connection this many milliseconds after accepting it; 0 for never.
    CloseAfter: Integer;
    // Response bytes per request; an entry with a reset code other than -1 resets the stream instead.
    Responses: array of TBytes;
    ResetCodes: array of Int64;
    // Creates the server on a free loopback port with aAlpn and aParams, accepting 0-RTT with aEarly;
    // Start it after filling the script.
    constructor Create(const aAlpn: AnsiString; const aParams: TQuicTransportParams; aEarly: Boolean = False);
    destructor Destroy; override;
    // Adds a response.
    procedure Add(const aResponse: TBytes; aReset: Int64 = -1);
    // Waits until a connection was closed by the client; its error code, or -1 on timeout.
    function WaitCloseCode: Int64;
    // UDP port of the server.
    function Port: Word;
  end;

  TTestH3ClientScript = class(TTestCase)
  private
    FServer: TScriptServer;
    FClient: TFPHTTP3Client;
    FStored: Integer;
    FLoaded: Integer;
    procedure AltSvcStored(Sender: TObject; const aOrigin: String; var aEntry: TH3AltSvc);
    procedure AltSvcLoad(Sender: TObject; const aOrigin: String; var aEntry: TH3AltSvc);
    procedure StartServer(aParams: TQuicTransportParams; const aAlpn: AnsiString = 'h3');
    function URL: String;
    function GetError: String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInterimAndTrailers;
    procedure TestContentLengthStopsReading;
    procedure TestDataBeforeHeaders;
    procedure TestPushPromise;
    procedure TestPushPromiseInBody;
    procedure TestFrameInBody;
    procedure TestFrameAfterTrailers;
    procedure TestMalformedFields;
    procedure TestNoHeaders;
    procedure TestTruncatedFrames;
    procedure TestFieldSectionTooLarge;
    procedure TestQpackError;
    procedure TestRequestRejected;
    procedure TestRejectedTwice;
    procedure TestStreamReset;
    procedure TestGoaway;
    procedure TestControlErrors;
    procedure TestServerBidiStream;
    procedure TestStreamLimit;
    procedure TestClosedWhileWaiting;
    procedure TestWrongAlpn;
    procedure TestHandshakeTimeout;
    procedure TestParseAltSvc;
    procedure TestAltSvcCache;
    procedure TestValidateResponseFields;
  end;

implementation

const
  Timeout = 10000;

function Headers(const aStatus: RawByteString; const aExtra: TH3Fields = nil): TBytes;

begin
  Result:=H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection(Concat([H3Field(':status',aStatus)],aExtra)));
end;


function Data(const aText: RawByteString): TBytes;

begin
  Result:=H3EncodeFrame(H3_FRAME_DATA,TEncoding.UTF8.GetAnsiBytes(aText));
end;


function Control(const aFrames: TBytes): TBytes;

begin
  Result:=Concat(H3EncodeVarInt(H3_STREAM_CONTROL),
    H3EncodeFrame(H3_FRAME_SETTINGS,H3EncodeSettings(H3DefaultSettings)),aFrames);
end;


{ TScriptServer }

constructor TScriptServer.Create(const aAlpn: AnsiString; const aParams: TQuicTransportParams; aEarly: Boolean);

var
  lTLS: TQuicTLSConfig;

begin
  lTLS:=Default(TQuicTLSConfig);
  lTLS.Alpn:=[aAlpn];
  lTLS.EnableEarlyData:=aEarly;
  lTLS.CertificateFile:=TestDataDir+'server.crt';
  lTLS.PrivateKeyFile:=TestDataDir+'server.key';
  FServer:=TQuicServer.Create(lTLS,aParams);
  FServer.Listen('127.0.0.1',0);
  FConnections:=TFPList.Create;
  FStreams:=TFPList.Create;
  FCloseCode:=-1;
  inherited Create(True);
end;


destructor TScriptServer.Destroy;

var
  I: Integer;

begin
  Terminate;
  WaitFor;
  for I:=0 to FStreams.Count-1 do
    TQuicStreamAdapter(FStreams[I]).Free;
  FStreams.Free;
  for I:=0 to FConnections.Count-1 do
    TQuicEndpointConnection(FConnections[I]).Free;
  FConnections.Free;
  FServer.Free;
  inherited Destroy;
end;


procedure TScriptServer.Add(const aResponse: TBytes; aReset: Int64);

begin
  Insert(aResponse,Responses,Length(Responses));
  Insert(aReset,ResetCodes,Length(ResetCodes));
end;


function TScriptServer.Port: Word;

begin
  Result:=FServer.Port;
end;


procedure TScriptServer.Serve(aConnection: TQuicEndpointConnection);

var
  lStream: TQuicStreamAdapter;
  lBuffer: array[0..4095] of Byte;
  I: Integer;

begin
  lStream:=aConnection.AcceptStream(20);
  if lStream=nil then
    Exit;
  FStreams.Add(lStream);
  if lStream.StreamId and 2<>0 then
    Exit;
  lStream.Timeout:=Timeout;
  repeat
  until lStream.Read(lBuffer[0],SizeOf(lBuffer))=0;
  I:=FNext;
  Inc(FNext);
  if I>High(Responses) then
    Exit;
  if ResetCodes[I]>=0 then
    lStream.Reset(ResetCodes[I])
  else
    begin
    if Length(Responses[I])>0 then
      lStream.WriteBuffer(Responses[I][0],Length(Responses[I]));
    lStream.Finish;
    end;
end;


procedure TScriptServer.Execute;

var
  lConnection: TQuicEndpointConnection;
  lStream: TQuicStreamAdapter;
  lStarted: array of QWord;
  I: Integer;

begin
  lStarted:=nil;
  while not Terminated do
    begin
    lConnection:=FServer.Accept(20);
    if lConnection<>nil then
      begin
      FConnections.Add(lConnection);
      Insert(GetTickCount64,lStarted,Length(lStarted));
      if Control<>nil then
        begin
        lStream:=lConnection.OpenStream(False);
        lStream.WriteBuffer(Control[0],Length(Control));
        FStreams.Add(lStream);
        end;
      if OpenBidi then
        begin
        lStream:=lConnection.OpenStream(True);
        lStream.WriteBuffer(Control[0],1);
        FStreams.Add(lStream);
        end;
      end;
    for I:=0 to FConnections.Count-1 do
      begin
      lConnection:=TQuicEndpointConnection(FConnections[I]);
      if lConnection.State<qcsClosing then
        begin
        if (CloseAfter>0) and (GetTickCount64>lStarted[I]+QWord(CloseAfter)) then
          lConnection.Close(H3_NO_ERROR,'')
        else
          try
            Serve(lConnection);
          except
            on EQuicStreamError do
              ;
          end;
        end
      else if not FClosed then
        begin
        FServer.Lock;
        try
          FCloseCode:=lConnection.Connection.CloseErrorCode;
        finally
          FServer.Unlock;
        end;
        FClosed:=True;
        end;
      end;
    end;
end;


function TScriptServer.WaitCloseCode: Int64;

var
  lEnd: QWord;

begin
  lEnd:=GetTickCount64+Timeout;
  while not FClosed and (GetTickCount64<lEnd) do
    Sleep(10);
  Result:=FCloseCode;
end;


{ TTestH3ClientScript }

procedure TTestH3ClientScript.SetUp;

begin
  NeedOpenSSL;
  FServer:=nil;
  FStored:=0;
  FLoaded:=0;
  FClient:=TFPHTTP3Client.Create(nil);
  FClient.Discovery:=h3dExplicitOnly;
  FClient.IOTimeout:=Timeout;
  FClient.ConnectTimeout:=Timeout;
end;


procedure TTestH3ClientScript.TearDown;

begin
  FClient.Free;
  FServer.Free;
end;


procedure TTestH3ClientScript.StartServer(aParams: TQuicTransportParams; const aAlpn: AnsiString);

begin
  if FServer=nil then
    FServer:=TScriptServer.Create(aAlpn,aParams);
  FServer.Start;
end;


function TTestH3ClientScript.URL: String;

begin
  if FServer=nil then
    StartServer(QuicDefaultEndpointParams);
  if FServer.Suspended then
    FServer.Start;
  Result:=Format('https://127.0.0.1:%d/',[FServer.Port]);
end;


function TTestH3ClientScript.GetError: String;

begin
  Result:='';
  try
    FClient.Get(URL);
    Fail('Request did not fail');
  except
    on E: EHTTPClient do
      Result:=E.Message;
  end;
end;


procedure TTestH3ClientScript.AltSvcStored(Sender: TObject; const aOrigin: String; var aEntry: TH3AltSvc);

begin
  Inc(FStored);
end;


procedure TTestH3ClientScript.AltSvcLoad(Sender: TObject; const aOrigin: String; var aEntry: TH3AltSvc);

begin
  Inc(FLoaded);
  if aOrigin='stored:443' then
    begin
    aEntry.Host:='alt';
    aEntry.Port:=8443;
    aEntry.Expires:=IncHour(LocalTimeToUniversal(Now),1);
    end;
end;


procedure TTestH3ClientScript.TestInterimAndTrailers;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(H3EncodeFrame($21,TEncoding.UTF8.GetAnsiBytes('ab')),Headers('103'),Headers('200'),
    H3EncodeFrame($21,nil),Data(''),Data('ok'),
    H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection([H3Field('x-sum','1')]))));
  AssertEquals('Body after interim response and unknown frames','ok',FClient.Get(URL));
  AssertEquals('Final status',200,FClient.ResponseStatusCode);
end;


procedure TTestH3ClientScript.TestContentLengthStopsReading;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(Headers('200',[H3Field('content-length','2')]),Data('ok'),Data('ignored')));
  FServer.Add(Concat(Headers('200'),Data('next')));
  AssertEquals('Body up to the content length','ok',FClient.Get(URL));
  AssertEquals('Connection still usable','next',FClient.Get(URL));
end;


procedure TTestH3ClientScript.TestDataBeforeHeaders;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(Data('x'),Headers('200')));
  AssertTrue('Error reported',Pos('HTTP/3 error',GetError)>0);
  AssertEquals('Connection closed with H3_FRAME_UNEXPECTED',H3_FRAME_UNEXPECTED,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestPushPromise;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(H3EncodeFrame(H3_FRAME_PUSH_PROMISE,H3EncodeVarInt(0)));
  GetError;
  AssertEquals('H3_ID_ERROR',H3_ID_ERROR,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestPushPromiseInBody;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(Headers('200'),Data('a'),H3EncodeFrame(H3_FRAME_PUSH_PROMISE,H3EncodeVarInt(0))));
  GetError;
  AssertEquals('H3_ID_ERROR',H3_ID_ERROR,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestFrameInBody;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(Headers('200'),H3EncodeFrame(H3_FRAME_SETTINGS,nil)));
  GetError;
  AssertEquals('H3_FRAME_UNEXPECTED',H3_FRAME_UNEXPECTED,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestFrameAfterTrailers;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(Headers('200'),H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection([])),Data('x')));
  GetError;
  AssertEquals('H3_FRAME_UNEXPECTED',H3_FRAME_UNEXPECTED,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestMalformedFields;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection([H3Field(':status','200'),
    H3Field('X-Upper','1')])));
  FServer.Add(Concat(Headers('200'),H3EncodeFrame(H3_FRAME_HEADERS,
    QpackEncodeFieldSection([H3Field(':status','200')]))));
  FServer.Add(Concat(Headers('200'),Data('fine')));
  AssertTrue('Malformed response',Pos('Malformed',GetError)>0);
  AssertTrue('Malformed trailers',Pos('Malformed',GetError)>0);
  AssertEquals('Connection still usable','fine',FClient.Get(URL));
end;


procedure TTestH3ClientScript.TestNoHeaders;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(nil);
  AssertTrue('Response without HEADERS',Pos('Malformed',GetError)>0);
end;


procedure TTestH3ClientScript.TestTruncatedFrames;

var
  lHeaders: TBytes;

begin
  lHeaders:=Headers('200');
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(lHeaders,QuicHexToBytes('00')));
  AssertTrue('Frame header cut',Pos('HTTP/3 error',GetError)>0);
  AssertEquals('H3_FRAME_ERROR',H3_FRAME_ERROR,FServer.WaitCloseCode);
  FServer.Free;
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Concat(lHeaders,QuicHexToBytes('000a6162')));
  AssertTrue('DATA payload cut',Pos('HTTP/3 error',GetError)>0);
  FServer.Free;
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Copy(lHeaders,0,Length(lHeaders)-1));
  AssertTrue('HEADERS payload cut',Pos('HTTP/3 error',GetError)>0);
end;


procedure TTestH3ClientScript.TestFieldSectionTooLarge;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(Headers('200',[H3Field('x-big',StringOfChar('a',100))]));
  FClient.MaxFieldSectionSize:=50;
  AssertTrue('Field section limit',Pos('Malformed',GetError)>0);
end;


procedure TTestH3ClientScript.TestQpackError;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(H3EncodeFrame(H3_FRAME_HEADERS,QuicHexToBytes('0100')));
  GetError;
  AssertEquals('QPACK_DECOMPRESSION_FAILED',QPACK_DECOMPRESSION_FAILED,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestRequestRejected;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(nil,H3_REQUEST_REJECTED);
  FServer.Add(Concat(Headers('200'),Data('retried')));
  AssertEquals('Rejected request repeated','retried',FClient.Get(URL));
end;


procedure TTestH3ClientScript.TestRejectedTwice;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(nil,H3_REQUEST_REJECTED);
  FServer.Add(nil,H3_REQUEST_REJECTED);
  AssertTrue('Second rejection reported',Pos('rejected',GetError)>0);
end;


procedure TTestH3ClientScript.TestStreamReset;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Add(nil,H3_INTERNAL_ERROR);
  try
    FClient.Get(URL);
    Fail('Reset not reported');
  except
    on EHTTPClientSocket do
      ;
  end;
end;


procedure TTestH3ClientScript.TestGoaway;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Control:=Control(Concat(H3EncodeFrame(H3_FRAME_CANCEL_PUSH,H3EncodeVarInt(0)),
    H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(4))));
  FServer.Add(Concat(Headers('200'),Data('first')));
  FServer.Add(Concat(Headers('200'),Data('second')));
  AssertEquals('First request','first',FClient.Get(URL));
  Sleep(100);
  AssertEquals('Second request','second',FClient.Get(URL));
  AssertEquals('New connection after GOAWAY',2,FServer.FConnections.Count);
end;


procedure TTestH3ClientScript.TestControlErrors;

var
  lCases: array of TBytes;
  lCodes: array of QWord;
  I: Integer;

begin
  lCases:=[Control(H3EncodeFrame(H3_FRAME_MAX_PUSH_ID,H3EncodeVarInt(0))),
           Control(H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(1))),
           Control(Concat(H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(8)),
             H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(12)))),
           H3EncodeVarInt(H3_STREAM_PUSH)];
  lCodes:=[H3_FRAME_UNEXPECTED,H3_ID_ERROR,H3_ID_ERROR,H3_ID_ERROR];
  for I:=0 to High(lCases) do
    begin
    FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
    try
      FServer.Control:=lCases[I];
      FServer.Add(Concat(Headers('200'),Data('x')));
      FClient.Get(URL);
      Sleep(100);
      FClient.Pool.Disconnect;
      AssertEquals('Case '+IntToStr(I),Int64(lCodes[I]),FServer.WaitCloseCode);
    finally
      FreeAndNil(FServer);
    end;
    end;
end;


procedure TTestH3ClientScript.TestServerBidiStream;

begin
  FServer:=TScriptServer.Create('h3',QuicDefaultEndpointParams);
  FServer.Control:=Control(nil);
  FServer.OpenBidi:=True;
  FServer.Add(Concat(Headers('200'),Data('x')));
  FClient.Get(URL);
  AssertEquals('H3_STREAM_CREATION_ERROR',H3_STREAM_CREATION_ERROR,FServer.WaitCloseCode);
end;


procedure TTestH3ClientScript.TestStreamLimit;

var
  lParams: TQuicTransportParams;

begin
  lParams:=QuicDefaultEndpointParams;
  lParams.InitialMaxStreamsBidi:=0;
  FServer:=TScriptServer.Create('h3',lParams);
  FClient.IOTimeout:=300;
  AssertTrue('No stream credit',Pos('No HTTP/3 request stream',GetError)>0);
end;


procedure TTestH3ClientScript.TestClosedWhileWaiting;

var
  lParams: TQuicTransportParams;

begin
  lParams:=QuicDefaultEndpointParams;
  lParams.InitialMaxStreamsBidi:=0;
  FServer:=TScriptServer.Create('h3',lParams);
  FServer.CloseAfter:=200;
  AssertTrue('Connection closed while waiting for credit',Pos('connection closed',GetError)>0);
end;


procedure TTestH3ClientScript.TestWrongAlpn;

begin
  FServer:=TScriptServer.Create('hq-interop',QuicDefaultEndpointParams);
  try
    FClient.Get(URL);
    Fail('Connected without h3');
  except
    on EHTTP3Connect do
      ;
  end;
end;


procedure TTestH3ClientScript.TestHandshakeTimeout;

var
  lHandshake: TScriptServer;
  lPort: Word;

begin
  lHandshake:=TScriptServer.Create('h3',QuicDefaultEndpointParams,True);
  try
    lHandshake.Add(Concat(Headers('200'),Data('first')));
    lHandshake.Start;
    lPort:=lHandshake.Port;
    FClient.EnableEarlyData:=True;
    FClient.Get(Format('https://127.0.0.1:%d/',[lPort]));
    Sleep(200);
  finally
    lHandshake.Free;
  end;
  FClient.Pool.Disconnect;
  FClient.IOTimeout:=300;
  FClient.ConnectTimeout:=300;
  try
    FClient.Get(Format('https://127.0.0.1:%d/',[lPort]));
  except
    on EHTTPClient do
      ;
  end;
  try
    FClient.Post(Format('https://127.0.0.1:%d/',[lPort]));
    Fail('POST without a handshake');
  except
    on EHTTP3Connect do
      ;
  end;
end;


procedure TTestH3ClientScript.TestParseAltSvc;

var
  lHost: String;
  lPort: Word;
  lMaxAge: Int64;
  lClear: Boolean;

begin
  AssertFalse('clear',H3ParseAltSvc(' Clear ',lHost,lPort,lMaxAge,lClear));
  AssertTrue('clear flag',lClear);
  AssertTrue('Origin host',H3ParseAltSvc('h3=":443"',lHost,lPort,lMaxAge,lClear));
  AssertEquals('No host','',lHost);
  AssertEquals('Port',443,lPort);
  AssertEquals('Default max age',DefaultAltSvcMaxAge,lMaxAge);
  AssertTrue('First h3 entry',H3ParseAltSvc('h2=":443", h3-29=":1", h3="alt.example:8443"; ma=60; persist=1, '+
    'h3=":9"',lHost,lPort,lMaxAge,lClear));
  AssertEquals('Alternative host','alt.example',lHost);
  AssertEquals('Alternative port',8443,lPort);
  AssertEquals('ma',60,lMaxAge);
  AssertTrue('IPv6 host',H3ParseAltSvc('h3="[::1]:4433"; ma="30"',lHost,lPort,lMaxAge,lClear));
  AssertEquals('IPv6 literal','::1',lHost);
  AssertEquals('Quoted ma',30,lMaxAge);
  AssertTrue('Escapes',H3ParseAltSvc('h3="h\"x:1"',lHost,lPort,lMaxAge,lClear));
  AssertEquals('Escaped quote','h"x',lHost);
  AssertTrue('Unquoted value',H3ParseAltSvc('h3=:7; ma',lHost,lPort,lMaxAge,lClear));
  AssertEquals('Unquoted port',7,lPort);
  AssertFalse('No port',H3ParseAltSvc('h3="host"',lHost,lPort,lMaxAge,lClear));
  AssertFalse('Bad port',H3ParseAltSvc('h3=":70000"',lHost,lPort,lMaxAge,lClear));
  AssertFalse('No alternative',H3ParseAltSvc('garbage',lHost,lPort,lMaxAge,lClear));
  AssertFalse('Empty',H3ParseAltSvc('',lHost,lPort,lMaxAge,lClear));
end;


procedure TTestH3ClientScript.TestAltSvcCache;

var
  lCache: TH3AltSvcCache;
  lEntry: TH3AltSvc;

begin
  lCache:=TH3AltSvcCache.Create;
  try
    lCache.OnStore:=@AltSvcStored;
    lCache.OnLoad:=@AltSvcLoad;
    AssertFalse('Unknown origin',lCache.Lookup('none:443',lEntry));
    AssertEquals('OnLoad called',1,FLoaded);
    AssertTrue('Loaded origin',lCache.Lookup('stored:443',lEntry));
    AssertEquals('Loaded host','alt',lEntry.Host);
    AssertEquals('Loaded entry kept in memory',1,FStored);
    AssertTrue('From memory',lCache.Lookup('stored:443',lEntry));
    AssertEquals('OnLoad not called again',2,FLoaded);
    lCache.Update('a:443','a','h3=":443"; ma=60');
    AssertTrue('Updated',lCache.Lookup('a:443',lEntry));
    AssertEquals('Origin host used','a',lEntry.Host);
    lCache.Update('a:443','a','h2=":443"');
    AssertFalse('Replaced without h3',lCache.Lookup('a:443',lEntry));
    lCache.Update('a:443','a','h3=":443"');
    lCache.Update('a:443','a','clear');
    AssertFalse('Cleared',lCache.Lookup('a:443',lEntry));
    lCache.Update('b:443','b','h3=":443"; ma=0');
    AssertFalse('Expired',lCache.Lookup('b:443',lEntry));
    lCache.Update('c:443','c','h3=":443"');
    lCache.MarkBroken('c:443');
    lCache.MarkBroken('unknown:443');
    AssertFalse('Broken',lCache.Lookup('c:443',lEntry));
    lCache.Update('c:443','c','h3=":444"');
    AssertTrue('Other alternative not broken',lCache.Lookup('c:443',lEntry));
    lCache.BrokenTime:=0;
    lCache.MarkBroken('c:443');
    AssertTrue('Broken time over',lCache.Lookup('c:443',lEntry));
    AssertEquals('Broken time',0,lCache.BrokenTime);
  finally
    lCache.Free;
  end;
end;


procedure TTestH3ClientScript.TestValidateResponseFields;

var
  lCases: array of TH3Fields;
  I: Integer;

begin
  H3ValidateResponseFields([H3Field(':status','204'),H3Field('te','trailers')],False);
  H3ValidateResponseFields([H3Field('x-sum','1')],True);
  lCases:=[[H3Field('','1')],
           [H3Field('X','1')],
           [H3Field(':status','200'),H3Field(':status','200')],
           [H3Field(':path','/')],
           [H3Field('a','1'),H3Field(':status','200')],
           [H3Field(':status','20')],
           [H3Field(':status','600')],
           [H3Field(':status','abc')],
           [H3Field(':status','200'),H3Field('connection','close')],
           [H3Field(':status','200'),H3Field('te','gzip')],
           [H3Field('a','1')]];
  for I:=0 to High(lCases) do
    try
      H3ValidateResponseFields(lCases[I],False);
      Fail('Case '+IntToStr(I)+' accepted');
    except
      on E: EHTTP3Error do
        AssertEquals('Case '+IntToStr(I),H3_MESSAGE_ERROR,E.ErrorCode);
    end;
  try
    H3ValidateResponseFields([H3Field(':status','200')],True);
    Fail('Pseudo-header in trailers accepted');
  except
    on E: EHTTP3Error do
      AssertEquals('Trailers',H3_MESSAGE_ERROR,E.ErrorCode);
  end;
end;


initialization
  RegisterTest(TTestH3ClientScript);
end.
