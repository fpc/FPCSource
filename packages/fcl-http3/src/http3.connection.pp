{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 server connection (RFC 9114): a thread reads the streams of one QUIC connection, a thread per request.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit Http3.Connection;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpWeb.Http.Defs, FpWeb.Http.Server, FpQuic.Connection,
  FpQuic.Endpoint, Http3.Consts, Http3.Frames, Http3.Qpack, Http3.Request,
  Http3.Control;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, httpdefs, fphttpserver, FpQuic.Connection, FpQuic.Endpoint, Http3.Consts, Http3.Frames, Http3.Qpack,
  Http3.Request, Http3.Control;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Limits and settings of HTTP/3 server connections.
  TH3ConnectionConfig = record
    // Server whose HandleRequest serves the requests.
    WebServer: TFPCustomHttpServer;
    // Largest request field section accepted, in bytes.
    MaxFieldSectionSize: QWord;
    // Largest request body accepted, in bytes; larger requests get 413.
    MaxBodySize: QWord;
  end;

  // Error notification: aError is the HTTP/3 error code the connection or a stream was closed with.
  TH3ErrorEvent = procedure(Sender: TObject; aError: QWord; const aMessage: String) of object;

  TH3ServerConnection = class;

  // Server role of a session: request streams are passed to the owning connection.
  TH3ServerSession = class(TH3Session)
  private
    FOwner: TH3ServerConnection;
  protected
    function AcceptBidi(aState: TH3StreamState): Boolean; override;
    procedure ProcessRequest(aState: TH3StreamState); override;
  end;

  // Serves the HTTP/3 requests of one QUIC connection in its own thread; the creator frees it after WaitFor.
  TH3ServerConnection = class(TThread)
  private
    FEndpoint: TQuicEndpoint;
    FConnection: TQuicEndpointConnection;
    FSession: TH3ServerSession;
    FConfig: TH3ConnectionConfig;
    FStopping: Boolean;
    FGoawaySent: Boolean;
    FGoawayId: QWord;
    FNextRequestId: QWord;
    FActiveRequests: Integer;
    FResponseIds: array of QWord;
    FOnError: TH3ErrorEvent;
    function Quic: TQuicConnection;
    procedure AcceptRequest(aState: TH3StreamState);
    procedure ProcessRequest(aState: TH3StreamState);
    procedure RequestComplete(aState: TH3StreamState);
    procedure StreamError(aState: TH3StreamState; aCode: QWord; const aMessage: String);
    procedure SendGoaway;
    function HasRequestStreams: Boolean;
    function ResponsesInFlight: Boolean;
    procedure DoError(aCode: QWord; const aMessage: String);
  protected
    procedure Execute; override;
  public
    // Creates the thread serving aConnection of aEndpoint; it starts at once and owns aConnection.
    constructor Create(aEndpoint: TQuicEndpoint; aConnection: TQuicEndpointConnection;
      const aConfig: TH3ConnectionConfig; aOnError: TH3ErrorEvent);
    destructor Destroy; override;
    // Sends GOAWAY, finishes the requests in progress and closes the connection.
    procedure Stop;
    // QUIC connection served.
    property Connection: TQuicEndpointConnection read FConnection;
    // Number of requests being handled.
    property ActiveRequests: Integer read FActiveRequests;
  end;

  // Handles one request: passes it to the web server and sends the response.
  TH3RequestThread = class(TThread)
  private
    FOwner: TH3ServerConnection;
    FRequest: TH3Request;
    FStream: TQuicStreamAdapter;
    FStatus: Integer;
  protected
    procedure Execute; override;
  public
    // Creates the thread handling aRequest on aStream; aStatus other than 0 answers with that status without
    // calling the web server. The thread frees itself, the request and the stream.
    constructor Create(aOwner: TH3ServerConnection; aRequest: TH3Request; aStream: TQuicStreamAdapter;
      aStatus: Integer);
  end;

implementation

const
  // Longest wait for the acknowledgement of responses before a connection without requests is closed, in ms.
  DrainTimeout = 5000;

{ TH3ServerSession }

function TH3ServerSession.AcceptBidi(aState: TH3StreamState): Boolean;

begin
  FOwner.AcceptRequest(aState);
  Result:=True;
end;


procedure TH3ServerSession.ProcessRequest(aState: TH3StreamState);

begin
  FOwner.ProcessRequest(aState);
end;


{ TH3RequestThread }

constructor TH3RequestThread.Create(aOwner: TH3ServerConnection; aRequest: TH3Request; aStream: TQuicStreamAdapter;
  aStatus: Integer);

begin
  FOwner:=aOwner;
  FRequest:=aRequest;
  FStream:=aStream;
  FStatus:=aStatus;
  FreeOnTerminate:=True;
  InterLockedIncrement(aOwner.FActiveRequests);
  inherited Create(False);
end;


procedure TH3RequestThread.Execute;

var
  lRequest: TFPHTTPConnectionRequest;
  lResponse: TFPHTTPConnectionResponse;

begin
  lRequest:=FRequest;
  lResponse:=TH3Response.CreateH3(FRequest,FStream);
  try
    try
      if FStatus=0 then
        FOwner.FConfig.WebServer.HandleRequest(lRequest,lResponse)
      else
        lResponse.Code:=FStatus;
      if (lResponse<>nil) and not lResponse.ContentSent then
        lResponse.SendContent;
    except
      on E: Exception do
        begin
        FOwner.DoError(H3_INTERNAL_ERROR,E.Message);
        FStream.Reset(H3_INTERNAL_ERROR);
        end;
    end;
  finally
    lResponse.Free;
    lRequest.Free;
    FStream.Free;
    InterLockedDecrement(FOwner.FActiveRequests);
  end;
end;


{ TH3ServerConnection }

constructor TH3ServerConnection.Create(aEndpoint: TQuicEndpoint; aConnection: TQuicEndpointConnection;
  const aConfig: TH3ConnectionConfig; aOnError: TH3ErrorEvent);

begin
  FEndpoint:=aEndpoint;
  FConnection:=aConnection;
  FConfig:=aConfig;
  FOnError:=aOnError;
  FSession:=TH3ServerSession.Create(aEndpoint,aConnection,True);
  FSession.FOwner:=Self;
  inherited Create(False);
end;


destructor TH3ServerConnection.Destroy;

begin
  FSession.Free;
  FConnection.Free;
  inherited Destroy;
end;


function TH3ServerConnection.Quic: TQuicConnection;

begin
  Result:=FConnection.Connection;
end;


procedure TH3ServerConnection.Stop;

begin
  FStopping:=True;
end;


procedure TH3ServerConnection.DoError(aCode: QWord; const aMessage: String);

begin
  if Assigned(FOnError) then
    FOnError(Self,aCode,aMessage);
end;


procedure TH3ServerConnection.AcceptRequest(aState: TH3StreamState);

begin
  aState.Kind:=skRequest;
  if aState.Id>=FNextRequestId then
    FNextRequestId:=aState.Id+4;
  if FGoawaySent and (aState.Id>=FGoawayId) then
    StreamError(aState,H3_REQUEST_REJECTED,'Request after GOAWAY');
end;


procedure TH3ServerConnection.ProcessRequest(aState: TH3StreamState);

var
  lFrame: TH3Frame;
  lMax: QWord;

begin
  lMax:=FConfig.MaxBodySize;
  if FConfig.MaxFieldSectionSize>lMax then
    lMax:=FConfig.MaxFieldSectionSize;
  try
    while H3TakeFrame(aState.Buffer,lFrame,lMax) do
      case lFrame.FrameType of
        H3_FRAME_HEADERS:
          begin
          if aState.HaveTrailers then
            raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Frame after trailers');
          if aState.HaveHeaders then
            begin
            QpackDecodeFieldSection(lFrame.Payload,FConfig.MaxFieldSectionSize);
            aState.HaveTrailers:=True;
            end
          else
            begin
            aState.Fields:=QpackDecodeFieldSection(lFrame.Payload,FConfig.MaxFieldSectionSize);
            H3ValidateRequestFields(aState.Fields);
            aState.HaveHeaders:=True;
            end;
          end;
        H3_FRAME_DATA:
          begin
          if not aState.HaveHeaders or aState.HaveTrailers then
            raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'DATA outside the message body');
          if QWord(aState.Body.Size)+QWord(Length(lFrame.Payload))>FConfig.MaxBodySize then
            aState.TooLarge:=True
          else if Length(lFrame.Payload)>0 then
            aState.Body.WriteBuffer(lFrame.Payload[0],Length(lFrame.Payload));
          end;
        H3_FRAME_SETTINGS,
        H3_FRAME_GOAWAY,
        H3_FRAME_MAX_PUSH_ID,
        H3_FRAME_CANCEL_PUSH,
        H3_FRAME_PUSH_PROMISE,
        $02, $06, $08, $09:
          raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Frame not allowed on a request stream');
      end;
  except
    on E: EHTTP3Error do
      begin
      if (E.ErrorCode=H3_MESSAGE_ERROR) or (E.ErrorCode=H3_EXCESSIVE_LOAD) then
        begin
        StreamError(aState,E.ErrorCode,E.Message);
        Exit;
        end;
      raise;
      end;
  end;
  if Quic.StreamFinished(aState.Id) then
    RequestComplete(aState);
end;


procedure TH3ServerConnection.StreamError(aState: TH3StreamState; aCode: QWord; const aMessage: String);

begin
  DoError(aCode,aMessage);
  Quic.StopSending(aState.Id,aCode);
  Quic.ResetStream(aState.Id,aCode);
  FSession.RemoveStream(aState);
end;


procedure TH3ServerConnection.RequestComplete(aState: TH3StreamState);

var
  lRequest: TH3Request;
  lStatus: Integer;
  lLength: String;

begin
  if not aState.HaveHeaders then
    begin
    StreamError(aState,H3_REQUEST_INCOMPLETE,'Request without HEADERS');
    Exit;
    end;
  lRequest:=TH3Request.CreateFromFields(aState.Fields,Copy(aState.Body.Bytes,0,aState.Body.Size));
  lLength:=lRequest.GetFieldByName('Content-Length');
  if (lLength<>'') and (StrToInt64Def(lLength,-1)<>aState.Body.Size) and not aState.TooLarge then
    begin
    lRequest.Free;
    StreamError(aState,H3_MESSAGE_ERROR,'Content-Length does not match the body');
    Exit;
    end;
  lRequest.RemoteAddress:=FConnection.Address.Address;
  lRequest.IsEarlyData:=Quic.StreamIsEarly(aState.Id);
  lStatus:=0;
  if aState.TooLarge then
    lStatus:=413
  else if lRequest.IsEarlyData and not H3IsSafeMethod(lRequest.Method) then
    lStatus:=425;
  TH3RequestThread.Create(Self,lRequest,TQuicStreamAdapter.Create(FConnection,aState.Id),lStatus);
  Insert(aState.Id,FResponseIds,Length(FResponseIds));
  FSession.RemoveStream(aState);
end;


function TH3ServerConnection.HasRequestStreams: Boolean;

var
  I: Integer;

begin
  for I:=0 to FSession.Streams.Count-1 do
    if TH3StreamState(FSession.Streams[I]).Kind=skRequest then
      Exit(True);
  Result:=False;
end;


procedure TH3ServerConnection.SendGoaway;

begin
  FGoawayId:=FNextRequestId;
  FGoawaySent:=True;
  FSession.SendGoaway(FGoawayId);
end;


procedure TH3ServerConnection.Execute;

var
  lProgress, lDone: Boolean;
  lEnd: QWord;

begin
  lDone:=False;
  try
    repeat
      FEndpoint.Lock;
      try
        lProgress:=FSession.Service;
        if FStopping and FSession.LocalStreamsOpen and not FGoawaySent then
          SendGoaway;
        lDone:=(Quic.State>=qcsClosing) or (FGoawaySent and not HasRequestStreams and (FActiveRequests=0));
        FEndpoint.Flush(FConnection);
      finally
        FEndpoint.Unlock;
      end;
      if not lProgress and not lDone then
        FEndpoint.WaitSignal;
    until lDone;
  except
    on E: EHTTP3Error do
      begin
      DoError(E.ErrorCode,E.Message);
      FConnection.Close(E.ErrorCode,E.Message);
      end;
  end;
  while FActiveRequests>0 do
    FEndpoint.WaitSignal;
  lEnd:=GetTickCount64+DrainTimeout;
  while ResponsesInFlight and (GetTickCount64<lEnd) do
    FEndpoint.WaitSignal;
  if FConnection.State<qcsClosing then
    FConnection.Close(H3_NO_ERROR,'');
  FConnection.WaitClosed(1000);
end;


function TH3ServerConnection.ResponsesInFlight: Boolean;

var
  lId: QWord;

begin
  Result:=False;
  FEndpoint.Lock;
  try
    if Quic.State<qcsClosing then
      for lId in FResponseIds do
        Result:=Result or (Quic.StreamBuffered(lId)>0);
  finally
    FEndpoint.Unlock;
  end;
end;


end.
