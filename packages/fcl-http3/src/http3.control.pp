{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 (RFC 9114) control, QPACK and peer stream handling shared by clients and servers.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit Http3.Control;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpQuic.Connection, FpQuic.Endpoint, Http3.Consts,
  Http3.Frames, Http3.Qpack;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, FpQuic.Connection, FpQuic.Endpoint, Http3.Consts, Http3.Frames, Http3.Qpack;
{$ENDIF FPC_DOTTEDUNITS}

type
  TH3StreamKind = (skPending, skControl, skEncoder, skDecoder, skIgnored, skRequest);

  // Receive state of one peer-initiated stream.
  TH3StreamState = class
  public
    Id: QWord;
    Kind: TH3StreamKind;
    Buffer: TBytes;
    Fields: TH3Fields;
    HaveHeaders: Boolean;
    HaveTrailers: Boolean;
    HaveSettings: Boolean;
    Body: TBytesStream;
    TooLarge: Boolean;
    constructor Create(aId: QWord);
    destructor Destroy; override;
  end;

  // Local and peer control and QPACK streams of one HTTP/3 connection. Callers hold the endpoint lock.
  // Protocol violations raise EHTTP3Error with the connection error code.
  TH3Session = class
  private
    FEndpoint: TQuicEndpoint;
    FConnection: TQuicEndpointConnection;
    FIsServer: Boolean;
    FStreams: TFPList;
    FControlId: QWord;
    FLocalStreamsOpen: Boolean;
    FHaveControl: Boolean;
    FHaveEncoder: Boolean;
    FHaveDecoder: Boolean;
    FGoawayReceived: Boolean;
    FGoawayId: QWord;
    FPeerSettings: TH3Settings;
    procedure ProcessStream(aState: TH3StreamState);
    procedure ProcessUni(aState: TH3StreamState);
    procedure ProcessControl(aState: TH3StreamState);
    procedure ProcessGoaway(const aPayload: TBytes);
  protected
    // Called for a bidirectional stream opened by the peer; False makes it an H3_STREAM_CREATION_ERROR.
    function AcceptBidi(aState: TH3StreamState): Boolean; virtual;
    // Called with new data of a stream marked skRequest by AcceptBidi.
    procedure ProcessRequest(aState: TH3StreamState); virtual; abstract;
  public
    // Creates the session of aConnection; aIsServer selects the server role. aConnection is not owned.
    constructor Create(aEndpoint: TQuicEndpoint; aConnection: TQuicEndpointConnection; aIsServer: Boolean);
    destructor Destroy; override;
    // Transport connection.
    function Quic: TQuicConnection;
    // Opens the control stream with SETTINGS and the QPACK encoder and decoder streams.
    procedure OpenLocalStreams;
    // Removes and frees aState.
    procedure RemoveStream(aState: TH3StreamState);
    // Registers the streams opened by the peer; True when there was one.
    function AcceptStreams: Boolean;
    // Reads and processes the data of the peer streams; True when there was some.
    function ReadStreams: Boolean;
    // Opens the local streams once the handshake is complete, then accepts and reads peer streams; True on progress.
    function Service: Boolean;
    // Sends GOAWAY with aId on the control stream.
    procedure SendGoaway(aId: QWord);
    // Endpoint of the connection.
    property Endpoint: TQuicEndpoint read FEndpoint;
    // QUIC connection served.
    property Connection: TQuicEndpointConnection read FConnection;
    // Peer streams being received.
    property Streams: TFPList read FStreams;
    // True once the local control stream is open.
    property LocalStreamsOpen: Boolean read FLocalStreamsOpen;
    // True once the peer sent GOAWAY.
    property GoawayReceived: Boolean read FGoawayReceived;
    // Identifier of the last GOAWAY received.
    property GoawayId: QWord read FGoawayId;
    // Settings received from the peer; the defaults until its SETTINGS frame arrives.
    property PeerSettings: TH3Settings read FPeerSettings;
  end;

implementation

const
  ReadChunk = 65536;
  MaxControlFrame = 16384;

{ TH3StreamState }

constructor TH3StreamState.Create(aId: QWord);

begin
  Id:=aId;
  Body:=TBytesStream.Create;
end;


destructor TH3StreamState.Destroy;

begin
  Body.Free;
  inherited Destroy;
end;


{ TH3Session }

constructor TH3Session.Create(aEndpoint: TQuicEndpoint; aConnection: TQuicEndpointConnection; aIsServer: Boolean);

begin
  FEndpoint:=aEndpoint;
  FConnection:=aConnection;
  FIsServer:=aIsServer;
  FStreams:=TFPList.Create;
  FPeerSettings:=H3DefaultSettings;
end;


destructor TH3Session.Destroy;

var
  I: Integer;

begin
  for I:=0 to FStreams.Count-1 do
    TH3StreamState(FStreams[I]).Free;
  FStreams.Free;
  inherited Destroy;
end;


function TH3Session.Quic: TQuicConnection;

begin
  Result:=FConnection.Connection;
end;


procedure TH3Session.OpenLocalStreams;

var
  lId: QWord;

begin
  Quic.OpenStream(False,FControlId);
  Quic.WriteStream(FControlId,Concat(H3EncodeVarInt(H3_STREAM_CONTROL),
    H3EncodeFrame(H3_FRAME_SETTINGS,H3EncodeSettings(H3DefaultSettings))));
  Quic.OpenStream(False,lId);
  Quic.WriteStream(lId,H3EncodeVarInt(H3_STREAM_QPACK_ENCODER));
  Quic.OpenStream(False,lId);
  Quic.WriteStream(lId,H3EncodeVarInt(H3_STREAM_QPACK_DECODER));
  FLocalStreamsOpen:=True;
end;


procedure TH3Session.RemoveStream(aState: TH3StreamState);

begin
  FStreams.Remove(aState);
  aState.Free;
end;


function TH3Session.AcceptBidi(aState: TH3StreamState): Boolean;

begin
  Result:=False;
end;


function TH3Session.AcceptStreams: Boolean;

var
  lId: QWord;
  lState: TH3StreamState;

begin
  Result:=False;
  while Quic.AcceptStream(lId) do
    begin
    Result:=True;
    lState:=TH3StreamState.Create(lId);
    FStreams.Add(lState);
    if (lId and 2=0) and not AcceptBidi(lState) then
      raise EHTTP3Error.CreateCode(H3_STREAM_CREATION_ERROR,'Bidirectional stream from the server');
    end;
end;


function TH3Session.ReadStreams: Boolean;

var
  lBuffer: TBytes;
  lState: TH3StreamState;
  lCount, I: Integer;
  lCode: QWord;

begin
  Result:=False;
  lBuffer:=nil;
  SetLength(lBuffer,ReadChunk);
  I:=FStreams.Count-1;
  while I>=0 do
    begin
    lState:=TH3StreamState(FStreams[I]);
    Dec(I);
    repeat
      lCount:=Quic.ReadStream(lState.Id,@lBuffer[0],ReadChunk);
      if lCount>0 then
        begin
        Result:=True;
        lState.Buffer:=Concat(lState.Buffer,Copy(lBuffer,0,lCount));
        end;
    until lCount=0;
    if Quic.StreamReset(lState.Id,lCode) then
      begin
      if lState.Kind in [skControl,skEncoder,skDecoder] then
        raise EHTTP3Error.CreateCode(H3_CLOSED_CRITICAL_STREAM,'Critical stream reset');
      RemoveStream(lState);
      Result:=True;
      end
    else
      ProcessStream(lState);
    end;
end;


function TH3Session.Service: Boolean;

begin
  if not FLocalStreamsOpen and Quic.HandshakeComplete then
    OpenLocalStreams;
  Result:=AcceptStreams;
  Result:=ReadStreams or Result;
end;


procedure TH3Session.SendGoaway(aId: QWord);

begin
  Quic.WriteStream(FControlId,H3EncodeFrame(H3_FRAME_GOAWAY,H3EncodeVarInt(aId)));
end;


procedure TH3Session.ProcessStream(aState: TH3StreamState);

begin
  if aState.Kind=skPending then
    ProcessUni(aState);
  case aState.Kind of
    skControl:
      ProcessControl(aState);
    skEncoder:
      begin
      while (Length(aState.Buffer)>0) and (aState.Buffer[0]=$20) do
        Delete(aState.Buffer,0,1);
      if Length(aState.Buffer)>0 then
        raise EHTTP3Error.CreateCode(QPACK_ENCODER_STREAM_ERROR,'Dynamic table instruction');
      end;
    skDecoder,
    skIgnored:
      aState.Buffer:=nil;
    skRequest:
      ProcessRequest(aState);
  else
    ;
  end;
  if (aState.Kind in [skControl,skEncoder,skDecoder]) and Quic.StreamFinished(aState.Id) then
    raise EHTTP3Error.CreateCode(H3_CLOSED_CRITICAL_STREAM,'Critical stream closed');
  if (aState.Kind in [skPending,skIgnored]) and Quic.StreamFinished(aState.Id) then
    RemoveStream(aState);
end;


procedure TH3Session.ProcessUni(aState: TH3StreamState);

var
  lType: QWord;

begin
  if not H3TakeVarInt(aState.Buffer,lType) then
    Exit;
  case lType of
    H3_STREAM_CONTROL:
      begin
      if FHaveControl then
        raise EHTTP3Error.CreateCode(H3_STREAM_CREATION_ERROR,'Second control stream');
      FHaveControl:=True;
      aState.Kind:=skControl;
      end;
    H3_STREAM_QPACK_ENCODER:
      begin
      if FHaveEncoder then
        raise EHTTP3Error.CreateCode(H3_STREAM_CREATION_ERROR,'Second QPACK encoder stream');
      FHaveEncoder:=True;
      aState.Kind:=skEncoder;
      end;
    H3_STREAM_QPACK_DECODER:
      begin
      if FHaveDecoder then
        raise EHTTP3Error.CreateCode(H3_STREAM_CREATION_ERROR,'Second QPACK decoder stream');
      FHaveDecoder:=True;
      aState.Kind:=skDecoder;
      end;
    H3_STREAM_PUSH:
      if FIsServer then
        raise EHTTP3Error.CreateCode(H3_STREAM_CREATION_ERROR,'Push stream from a client')
      else
        raise EHTTP3Error.CreateCode(H3_ID_ERROR,'Push stream without MAX_PUSH_ID');
  else
    aState.Kind:=skIgnored;
    Quic.StopSending(aState.Id,H3_STREAM_CREATION_ERROR);
  end;
end;


procedure TH3Session.ProcessGoaway(const aPayload: TBytes);

var
  lId: QWord;

begin
  lId:=H3DecodeIdPayload(aPayload);
  if not FIsServer and (lId and 3<>0) then
    raise EHTTP3Error.CreateCode(H3_ID_ERROR,'GOAWAY with a stream that is not a request stream');
  if FGoawayReceived and (lId>FGoawayId) then
    raise EHTTP3Error.CreateCode(H3_ID_ERROR,'GOAWAY identifier increased');
  FGoawayReceived:=True;
  FGoawayId:=lId;
end;


procedure TH3Session.ProcessControl(aState: TH3StreamState);

var
  lFrame: TH3Frame;

begin
  while H3TakeFrame(aState.Buffer,lFrame,MaxControlFrame) do
    begin
    if not aState.HaveSettings and (lFrame.FrameType<>H3_FRAME_SETTINGS) then
      raise EHTTP3Error.CreateCode(H3_MISSING_SETTINGS,'First control frame is not SETTINGS');
    case lFrame.FrameType of
      H3_FRAME_SETTINGS:
        begin
        if aState.HaveSettings then
          raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Second SETTINGS frame');
        FPeerSettings:=H3DecodeSettings(lFrame.Payload);
        aState.HaveSettings:=True;
        end;
      H3_FRAME_GOAWAY:
        ProcessGoaway(lFrame.Payload);
      H3_FRAME_MAX_PUSH_ID:
        if FIsServer then
          H3DecodeIdPayload(lFrame.Payload)
        else
          raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'MAX_PUSH_ID from a server');
      H3_FRAME_CANCEL_PUSH:
        H3DecodeIdPayload(lFrame.Payload);
      H3_FRAME_DATA,
      H3_FRAME_HEADERS,
      H3_FRAME_PUSH_PROMISE,
      $02, $06, $08, $09:
        raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Frame not allowed on the control stream');
    end;
    end;
end;


end.
