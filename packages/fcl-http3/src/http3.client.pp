{
    This file is part of the Free Component Library (FCL)
    Copyright (c) 2026 by Michael Van Canneyt

    HTTP/3 client (RFC 9114) for fcl-web: TFPHTTPClient over QUIC, with Alt-Svc (RFC 7838) discovery.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit Http3.Client;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, System.SyncObjs, Fcl.UriParser, FpWeb.Http.Protocol, FpWeb.Http.Client,
  FpQuic.Connection, FpQuic.Endpoint, FpQuic.OpenSSL, Http3.Consts,
  Http3.Frames, Http3.Qpack, Http3.Control;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, SyncObjs, uriparser, httpprotocol, fphttpclient, FpQuic.Connection, FpQuic.Endpoint, FpQuic.OpenSSL,
  Http3.Consts, Http3.Frames, Http3.Qpack, Http3.Control;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Lifetime of an Alt-Svc entry without ma parameter, in seconds.
  DefaultAltSvcMaxAge = 86400;
  // Time an alternative is ignored after a failed connection, in seconds.
  DefaultAltSvcBrokenTime = 300;
  // Largest response field section accepted by default, in bytes.
  DefaultH3MaxFieldSectionSize = 65536;

type
  // When TFPHTTP3Client uses HTTP/3.
  TH3Discovery = (
    // Every request goes over HTTP/3; https URLs only.
    h3dExplicitOnly,
    // Requests go over TCP until the origin advertises HTTP/3 with Alt-Svc.
    h3dAuto);

  // HTTP/3 connection setup failed: no connection, handshake failure or wrong application protocol.
  EHTTP3Connect = class(EHTTPClient);

  // HTTP/3 alternative of an origin.
  TH3AltSvc = record
    // Host to connect to.
    Host: String;
    // UDP port to connect to; 0 for no alternative.
    Port: Word;
    // End of validity, UTC.
    Expires: TDateTime;
  end;

  // Event storing or loading the alternative of aOrigin; Port 0 on load means none, and on store that it was removed.
  TH3AltSvcEvent = procedure(Sender: TObject; const aOrigin: String; var aEntry: TH3AltSvc) of object;

  // Thread-safe in-memory HTTP/3 alternatives of origins (host:port), learned from Alt-Svc response headers.
  TH3AltSvcCache = class
  private
    FLock: TCriticalSection;
    FOrigins: array of String;
    FEntries: array of TH3AltSvc;
    FBroken: array of TDateTime;
    FBrokenTime: Cardinal;
    FOnStore: TH3AltSvcEvent;
    FOnLoad: TH3AltSvcEvent;
    function IndexOf(const aOrigin: String): Integer;
    procedure Store(const aOrigin: String; const aEntry: TH3AltSvc);
  public
    // Creates an empty cache.
    constructor Create;
    destructor Destroy; override;
    // Applies the Alt-Svc header value aValue received from aOrigin for the origin host aHost.
    procedure Update(const aOrigin, aHost, aValue: String);
    // Returns the valid, not broken alternative of aOrigin; calls OnLoad when none is in memory.
    function Lookup(const aOrigin: String; out aEntry: TH3AltSvc): Boolean;
    // Ignores the alternative of aOrigin for BrokenTime seconds.
    procedure MarkBroken(const aOrigin: String);
    // Time an alternative is ignored after a failed connection, in seconds.
    property BrokenTime: Cardinal read FBrokenTime write FBrokenTime;
    // Called after an alternative was stored or removed in memory, to keep it elsewhere.
    property OnStore: TH3AltSvcEvent read FOnStore write FOnStore;
    // Called when no alternative of an origin is in memory, to fetch it from elsewhere.
    property OnLoad: TH3AltSvcEvent read FOnLoad write FOnLoad;
  end;

  // HTTP/3 connection to one server, used for the requests of one origin.
  TH3ClientConnection = class(TH3Session)
  private
    FClient: TQuicClient;
    FKey: String;
    FUsers: Integer;
  public
    // Takes ownership of aClient and its connection aConnection; aKey identifies the origin and address.
    constructor Create(aClient: TQuicClient; aConnection: TQuicEndpointConnection; const aKey: String);
    // Closes the connection and frees the QUIC client.
    destructor Destroy; override;
    // Processes the control and QPACK streams of the server; a protocol violation closes the connection.
    procedure Poll;
    // True while new requests can be sent: not closing and no GOAWAY received.
    function Usable: Boolean;
    // True once the handshake is complete; requests sent before are 0-RTT data.
    function HandshakeDone: Boolean;
    // Opens a request stream, waiting up to aTimeout ms for stream credit; raises EHTTPClient when it cannot.
    function OpenRequest(aTimeout: Integer): TQuicStreamAdapter;
    // Asks the server to stop sending the rest of the response on aStream.
    procedure StopReading(aStream: TQuicStreamAdapter; aCode: QWord);
    // Closes the connection with the HTTP/3 error aCode.
    procedure CloseWithError(aCode: QWord; const aMessage: String);
    // Origin key the connection was made for.
    property Key: String read FKey;
  end;

  // Thread-safe HTTP/3 connections, session tickets and Alt-Svc knowledge shared by HTTP/3 clients.
  TH3ClientPool = class
  private
    FLock: TCriticalSection;
    FConnections: TFPList;
    FSessionCache: TQuicSessionCache;
    FAltSvc: TH3AltSvcCache;
    procedure Prune;
  public
    constructor Create;
    // Closes and frees all connections.
    destructor Destroy; override;
    // Returns a usable connection to aHost:aPort for aKey, connecting with aTLS when there is none.
    // With aEarly, a new connection may return before the handshake is complete. Raises EHTTP3Connect.
    function Acquire(const aKey, aHost: String; aPort: Word; const aTLS: TQuicTLSConfig; aTimeout: Integer;
      aEarly: Boolean): TH3ClientConnection;
    // Gives back a connection returned by Acquire.
    procedure Release(aConnection: TH3ClientConnection);
    // Closes and frees the connections not in use; the caches are kept.
    procedure Disconnect;
    // Number of open connections.
    function ConnectionCount: Integer;
    // Session tickets for resumption and 0-RTT.
    property SessionCache: TQuicSessionCache read FSessionCache;
    // HTTP/3 alternatives learned from Alt-Svc headers.
    property AltSvcCache: TH3AltSvcCache read FAltSvc;
  end;

  // TFPHTTPClient that sends https requests over HTTP/3.
  TFPHTTP3Client = class(TFPHTTPClient)
  private
    FDiscovery: TH3Discovery;
    FPool: TH3ClientPool;
    FOwnPool: TH3ClientPool;
    FEnableEarlyData: Boolean;
    FMaxFieldSectionSize: QWord;
    FUsedHTTP3: Boolean;
    FH3Active: Boolean;
    FH3Connection: TH3ClientConnection;
    FH3Stream: TQuicStreamAdapter;
    FEarlyStream: Boolean;
    FPrepared: TStringList;
    FInBuffer: TBytes;
    FInPos: Integer;
    FDataLeft: QWord;
    FFinished: Boolean;
    function GetPool: TH3ClientPool;
    function Fill: Boolean;
    function ReadBytes(aCount: QWord): TBytes;
    function TakeVarInt(out aValue: QWord): Boolean;
    function NextFrame(out aType, aLength: QWord): Boolean;
    function ReadFieldSection(aLength: QWord): TH3Fields;
    function StreamTimeout: Integer;
    procedure DoH3Method(const AMethod: String; const aURI: TURI; Stream: TStream;
      const AllowedResponseCodes: array of Integer; const aHost: String; aPort: Word);
    function RunH3Request(const AMethod: String; const aURI: TURI; Stream: TStream;
      const AllowedResponseCodes: array of Integer): Boolean;
    procedure RecordAltSvc(const aURI: TURI);
  protected
    // TLS settings of a new connection for the origin host aServerName.
    function TLSConfig(const aServerName: String): TQuicTLSConfig; virtual;
    procedure DoMethod(const AMethod, AURL: String; Stream: TStream;
      const AllowedResponseCodes: array of Integer); override;
    procedure SendRequest(const AMethod: String; URI: TURI); override;
    function WriteToSocket(const Buffer; Count: Longint): Longint; override;
    function ReadFromSocket(var Buffer; Count: Longint): Longint; override;
    function ReadResponseHeaders: Integer; override;
    function HandlesEventstream: Boolean; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // True when the last request went over HTTP/3.
    property UsedHTTP3: Boolean read FUsedHTTP3;
  published
    // When requests use HTTP/3.
    property Discovery: TH3Discovery read FDiscovery write FDiscovery default h3dAuto;
    // Shared connections and caches; a private pool is used when not assigned.
    property Pool: TH3ClientPool read GetPool write FPool;
    // Sends GET, HEAD and OPTIONS requests as 0-RTT data on resumed connections.
    property EnableEarlyData: Boolean read FEnableEarlyData write FEnableEarlyData default False;
    // Largest response field section accepted, in bytes.
    property MaxFieldSectionSize: QWord read FMaxFieldSectionSize write FMaxFieldSectionSize
      default DefaultH3MaxFieldSectionSize;
  end;

// Parses the Alt-Svc header value aValue: True with the first h3 alternative in aHost (empty for the origin host),
// aPort and aMaxAge (seconds); aClear is set for the value "clear".
function H3ParseAltSvc(const aValue: String; out aHost: String; out aPort: Word; out aMaxAge: Int64;
  out aClear: Boolean): Boolean;

// Checks the fields of a response field section (aTrailers for a trailer section); raises EHTTP3Error with
// H3_MESSAGE_ERROR when it is malformed.
procedure H3ValidateResponseFields(const aFields: TH3Fields; aTrailers: Boolean);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.DateUtils, System.Net.FPSockets, System.Net.Resolve, FpQuic.Buffers;
{$ELSE FPC_DOTTEDUNITS}
uses
  dateutils, fpsockets, resolve, FpQuic.Buffers;
{$ENDIF FPC_DOTTEDUNITS}

const
  ReadChunk = 65536;
  DefaultHttpsPort = 443;

type
  // An early request answered with 425: repeat it after the handshake.
  EH3TooEarly = class(Exception);

// Current UTC time.
function UtcNow: TDateTime;

begin
  Result:=LocalTimeToUniversal(Now);
end;


// Splits aValue at aSeparator outside double-quoted strings.
function SplitOutsideQuotes(const aValue: String; aSeparator: Char): TStringArray;

var
  I, lStart: Integer;
  lQuoted: Boolean;

begin
  Result:=nil;
  lQuoted:=False;
  lStart:=1;
  I:=1;
  while I<=Length(aValue) do
    begin
    if aValue[I]='"' then
      lQuoted:=not lQuoted
    else if lQuoted and (aValue[I]='\') then
      Inc(I)
    else if not lQuoted and (aValue[I]=aSeparator) then
      begin
      Insert(Trim(Copy(aValue,lStart,I-lStart)),Result,Length(Result));
      lStart:=I+1;
      end;
    Inc(I);
    end;
  Insert(Trim(Copy(aValue,lStart,Length(aValue)-lStart+1)),Result,Length(Result));
end;


// Removes the quotes and escapes of a quoted string; returns other values unchanged.
function Unquote(const aValue: String): String;

var
  I: Integer;

begin
  if (Length(aValue)<2) or (aValue[1]<>'"') or (aValue[Length(aValue)]<>'"') then
    Exit(aValue);
  Result:='';
  I:=2;
  while I<Length(aValue) do
    begin
    if (aValue[I]='\') and (I<Length(aValue)-1) then
      Inc(I);
    Result:=Result+aValue[I];
    Inc(I);
    end;
end;


// Splits an alt-authority into host and port; False when the port is missing or invalid.
function SplitAuthority(const aAuthority: String; out aHost: String; out aPort: Word): Boolean;

var
  lColon, lPort: Integer;

begin
  aPort:=0;
  lColon:=LastDelimiter(':',aAuthority);
  aHost:=Copy(aAuthority,1,lColon-1);
  if (aHost<>'') and (aHost[1]='[') and (aHost[Length(aHost)]=']') then
    aHost:=Copy(aHost,2,Length(aHost)-2);
  lPort:=StrToIntDef(Copy(aAuthority,lColon+1,Length(aAuthority)),0);
  Result:=(lColon>0) and (lPort>0) and (lPort<=65535);
  if Result then
    aPort:=lPort;
end;


function H3ParseAltSvc(const aValue: String; out aHost: String; out aPort: Word; out aMaxAge: Int64;
  out aClear: Boolean): Boolean;

var
  lAlternative, lParameter: String;
  lParts: TStringArray;
  lEqual, I: Integer;

begin
  Result:=False;
  aHost:='';
  aPort:=0;
  aMaxAge:=DefaultAltSvcMaxAge;
  aClear:=SameText(Trim(aValue),'clear');
  if aClear then
    Exit;
  for lAlternative in SplitOutsideQuotes(aValue,',') do
    begin
    lParts:=SplitOutsideQuotes(lAlternative,';');
    lEqual:=Pos('=',lParts[0]);
    if (lEqual=0) or (Trim(Copy(lParts[0],1,lEqual-1))<>H3_ALPN) then
      Continue;
    if not SplitAuthority(Unquote(Trim(Copy(lParts[0],lEqual+1,Length(lParts[0])))),aHost,aPort) then
      Continue;
    for I:=1 to High(lParts) do
      begin
      lParameter:=lParts[I];
      lEqual:=Pos('=',lParameter);
      if (lEqual>0) and SameText(Trim(Copy(lParameter,1,lEqual-1)),'ma') then
        aMaxAge:=StrToInt64Def(Unquote(Trim(Copy(lParameter,lEqual+1,Length(lParameter)))),DefaultAltSvcMaxAge);
      end;
    Exit(True);
    end;
end;


// True for the methods sent as 0-RTT data: GET, HEAD and OPTIONS.
function IsSafeMethod(const aMethod: String): Boolean;

begin
  Result:=SameText(aMethod,'GET') or SameText(aMethod,'HEAD') or SameText(aMethod,'OPTIONS');
end;


// True for header names that are specific to a TCP connection.
function IsConnectionField(const aName: RawByteString): Boolean;

begin
  Result:=(aName='connection') or (aName='keep-alive') or (aName='proxy-connection')
          or (aName='transfer-encoding') or (aName='upgrade');
end;


// Returns the H3_MESSAGE_ERROR stream error aMessage.
function Malformed(const aMessage: String): EHTTP3Error;

begin
  Result:=EHTTP3Error.CreateCode(H3_MESSAGE_ERROR,aMessage);
end;


procedure H3ValidateResponseFields(const aFields: TH3Fields; aTrailers: Boolean);

var
  lField: TH3Field;
  lStatus: Integer;
  lRegular: Boolean;

begin
  lStatus:=0;
  lRegular:=False;
  for lField in aFields do
    begin
    if (lField.Name='') or (lField.Name<>LowerCase(lField.Name)) then
      raise Malformed('Invalid field name');
    if lField.Name[1]=':' then
      begin
      if aTrailers or lRegular or (lField.Name<>':status') or (lStatus<>0) then
        raise Malformed('Invalid pseudo-header '+lField.Name);
      lStatus:=StrToIntDef(lField.Value,0);
      if (Length(lField.Value)<>3) or (lStatus<100) or (lStatus>599) then
        raise Malformed('Invalid :status');
      end
    else
      begin
      lRegular:=True;
      if IsConnectionField(lField.Name) or ((lField.Name='te') and (lField.Value<>'trailers')) then
        raise Malformed('Connection-specific field '+lField.Name);
      end;
    end;
  if not aTrailers and (lStatus=0) then
    raise Malformed('Missing :status');
end;


{ TH3AltSvcCache }

constructor TH3AltSvcCache.Create;

begin
  FLock:=TCriticalSection.Create;
  FBrokenTime:=DefaultAltSvcBrokenTime;
end;


destructor TH3AltSvcCache.Destroy;

begin
  FLock.Free;
  inherited Destroy;
end;


function TH3AltSvcCache.IndexOf(const aOrigin: String): Integer;

begin
  Result:=High(FOrigins);
  while (Result>=0) and (FOrigins[Result]<>aOrigin) do
    Dec(Result);
end;


procedure TH3AltSvcCache.Store(const aOrigin: String; const aEntry: TH3AltSvc);

var
  lEntry: TH3AltSvc;
  I: Integer;

begin
  FLock.Enter;
  try
    I:=IndexOf(aOrigin);
    if I<0 then
      begin
      Insert(aOrigin,FOrigins,Length(FOrigins));
      Insert(aEntry,FEntries,Length(FEntries));
      Insert(TDateTime(0),FBroken,Length(FBroken));
      end
    else
      begin
      if (FEntries[I].Host<>aEntry.Host) or (FEntries[I].Port<>aEntry.Port) then
        FBroken[I]:=0;
      FEntries[I]:=aEntry;
      end;
  finally
    FLock.Leave;
  end;
  lEntry:=aEntry;
  if Assigned(FOnStore) then
    FOnStore(Self,aOrigin,lEntry);
end;


procedure TH3AltSvcCache.Update(const aOrigin, aHost, aValue: String);

var
  lEntry: TH3AltSvc;
  lMaxAge: Int64;
  lClear: Boolean;

begin
  lEntry:=Default(TH3AltSvc);
  if H3ParseAltSvc(aValue,lEntry.Host,lEntry.Port,lMaxAge,lClear) then
    begin
    if lEntry.Host='' then
      lEntry.Host:=aHost;
    lEntry.Expires:=IncSecond(UtcNow,lMaxAge);
    end;
  Store(aOrigin,lEntry);
end;


function TH3AltSvcCache.Lookup(const aOrigin: String; out aEntry: TH3AltSvc): Boolean;

var
  I: Integer;
  lNow: TDateTime;

begin
  aEntry:=Default(TH3AltSvc);
  lNow:=UtcNow;
  FLock.Enter;
  try
    I:=IndexOf(aOrigin);
    if I>=0 then
      begin
      aEntry:=FEntries[I];
      if FBroken[I]>lNow then
        Exit(False);
      end;
  finally
    FLock.Leave;
  end;
  if (I<0) and Assigned(FOnLoad) then
    begin
    FOnLoad(Self,aOrigin,aEntry);
    if aEntry.Port<>0 then
      Store(aOrigin,aEntry);
    end;
  Result:=(aEntry.Port<>0) and (aEntry.Expires>lNow);
end;


procedure TH3AltSvcCache.MarkBroken(const aOrigin: String);

var
  I: Integer;

begin
  FLock.Enter;
  try
    I:=IndexOf(aOrigin);
    if I>=0 then
      FBroken[I]:=IncSecond(UtcNow,FBrokenTime);
  finally
    FLock.Leave;
  end;
end;


{ TH3ClientConnection }

constructor TH3ClientConnection.Create(aClient: TQuicClient; aConnection: TQuicEndpointConnection;
  const aKey: String);

begin
  inherited Create(aClient,aConnection,False);
  FClient:=aClient;
  FKey:=aKey;
end;


destructor TH3ClientConnection.Destroy;

begin
  if Connection.State<qcsClosing then
    Connection.Close(H3_NO_ERROR,'');
  inherited Destroy;
  FClient.Free;
end;


procedure TH3ClientConnection.Poll;

var
  lCode: QWord;
  lMessage: String;

begin
  lCode:=0;
  Endpoint.Lock;
  try
    try
      if Quic.State<qcsClosing then
        Service;
      Endpoint.Flush(Connection);
    except
      on E: EHTTP3Error do
        begin
        lCode:=E.ErrorCode;
        lMessage:=E.Message;
        end;
    end;
  finally
    Endpoint.Unlock;
  end;
  if lCode<>0 then
    CloseWithError(lCode,lMessage);
end;


function TH3ClientConnection.Usable: Boolean;

begin
  Endpoint.Lock;
  try
    Result:=(Quic.State<qcsClosing) and not GoawayReceived;
  finally
    Endpoint.Unlock;
  end;
end;


function TH3ClientConnection.HandshakeDone: Boolean;

begin
  Endpoint.Lock;
  try
    Result:=Quic.HandshakeComplete;
  finally
    Endpoint.Unlock;
  end;
end;


function TH3ClientConnection.OpenRequest(aTimeout: Integer): TQuicStreamAdapter;

var
  lEnd: QWord;

begin
  lEnd:=GetTickCount64+QWord(aTimeout);
  repeat
    Result:=Connection.OpenStream(True);
    if Result<>nil then
      Exit;
    if not Usable then
      raise EHTTPClient.Create('HTTP/3 connection closed');
    Endpoint.WaitSignal;
  until GetTickCount64>=lEnd;
  raise EHTTPClient.Create('No HTTP/3 request stream available');
end;


procedure TH3ClientConnection.StopReading(aStream: TQuicStreamAdapter; aCode: QWord);

begin
  Endpoint.Lock;
  try
    Quic.StopSending(aStream.StreamId,aCode);
    Endpoint.Flush(Connection);
  finally
    Endpoint.Unlock;
  end;
end;


procedure TH3ClientConnection.CloseWithError(aCode: QWord; const aMessage: String);

begin
  Connection.Close(aCode,aMessage);
end;


{ TH3ClientPool }

constructor TH3ClientPool.Create;

begin
  FLock:=TCriticalSection.Create;
  FConnections:=TFPList.Create;
  FSessionCache:=TQuicSessionCache.Create;
  FAltSvc:=TH3AltSvcCache.Create;
end;


destructor TH3ClientPool.Destroy;

var
  I: Integer;

begin
  for I:=0 to FConnections.Count-1 do
    TH3ClientConnection(FConnections[I]).Free;
  FConnections.Free;
  FAltSvc.Free;
  FSessionCache.Free;
  FLock.Free;
  inherited Destroy;
end;


procedure TH3ClientPool.Prune;

var
  lConnection: TH3ClientConnection;
  I: Integer;

begin
  for I:=FConnections.Count-1 downto 0 do
    begin
    lConnection:=TH3ClientConnection(FConnections[I]);
    if (lConnection.FUsers=0) and not lConnection.Usable then
      begin
      FConnections.Delete(I);
      lConnection.Free;
      end;
    end;
end;


// Returns the address literal of aHost, resolving names to an IPv4 address; empty when unknown.
function ResolveHost(const aHost: String): String;

var
  lResolver: THostResolver;

begin
  if isIPv4Address(aHost) or isIPv6Address(aHost) then
    Exit(aHost);
  Result:='';
  lResolver:=THostResolver.Create(nil);
  try
    if lResolver.NameLookup(aHost) then
      Result:=lResolver.AddressAsString;
  finally
    lResolver.Free;
  end;
end;


function TH3ClientPool.Acquire(const aKey, aHost: String; aPort: Word; const aTLS: TQuicTLSConfig; aTimeout: Integer;
  aEarly: Boolean): TH3ClientConnection;

var
  lClient: TQuicClient;
  lConnection: TQuicEndpointConnection;
  lAddress: String;
  I: Integer;

begin
  FLock.Enter;
  try
    Prune;
    for I:=0 to FConnections.Count-1 do
      begin
      Result:=TH3ClientConnection(FConnections[I]);
      if (Result.FKey=aKey) and Result.Usable then
        begin
        Inc(Result.FUsers);
        Exit;
        end;
      end;
  finally
    FLock.Leave;
  end;
  lAddress:=ResolveHost(aHost);
  if lAddress='' then
    raise EHTTP3Connect.CreateFmt('Cannot resolve %s',[aHost]);
  lClient:=TQuicClient.Create(aTLS,QuicDefaultEndpointParams);
  try
    lClient.SessionCache:=FSessionCache;
    lConnection:=lClient.Connect(lAddress,aPort,aTimeout,aEarly);
    if (lConnection=nil) or ((lConnection.Alpn<>H3_ALPN) and lConnection.Connection.HandshakeComplete) then
      raise EHTTP3Connect.CreateFmt('No HTTP/3 connection to %s:%d',[aHost,aPort]);
  except
    lClient.Free;
    raise;
  end;
  {$push}{$warn 4046 off}
  Result:=TH3ClientConnection.Create(lClient,lConnection,aKey);
  {$pop}
  Result.FUsers:=1;
  FLock.Enter;
  try
    FConnections.Add(Result);
  finally
    FLock.Leave;
  end;
end;


procedure TH3ClientPool.Release(aConnection: TH3ClientConnection);

begin
  FLock.Enter;
  try
    Dec(aConnection.FUsers);
    Prune;
  finally
    FLock.Leave;
  end;
end;


procedure TH3ClientPool.Disconnect;

var
  lConnection: TH3ClientConnection;
  I: Integer;

begin
  FLock.Enter;
  try
    for I:=FConnections.Count-1 downto 0 do
      begin
      lConnection:=TH3ClientConnection(FConnections[I]);
      if lConnection.FUsers=0 then
        begin
        FConnections.Delete(I);
        lConnection.Free;
        end;
      end;
  finally
    FLock.Leave;
  end;
end;


function TH3ClientPool.ConnectionCount: Integer;

begin
  FLock.Enter;
  try
    Prune;
    Result:=FConnections.Count;
  finally
    FLock.Leave;
  end;
end;


{ TFPHTTP3Client }

constructor TFPHTTP3Client.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FDiscovery:=h3dAuto;
  FMaxFieldSectionSize:=DefaultH3MaxFieldSectionSize;
  FPrepared:=TStringList.Create;
end;


destructor TFPHTTP3Client.Destroy;

begin
  FPrepared.Free;
  FOwnPool.Free;
  inherited Destroy;
end;


function TFPHTTP3Client.GetPool: TH3ClientPool;

begin
  if FPool=nil then
    begin
    if FOwnPool=nil then
      FOwnPool:=TH3ClientPool.Create;
    Exit(FOwnPool);
    end;
  Result:=FPool;
end;


function TFPHTTP3Client.TLSConfig(const aServerName: String): TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=[H3_ALPN];
  Result.ServerName:=aServerName;
  Result.VerifyPeer:=VerifySSLCertificate;
  Result.CAFile:=CertCAFileName;
  Result.CAPath:=TrustedCertsDir;
  Result.EnableEarlyData:=FEnableEarlyData;
end;


function TFPHTTP3Client.StreamTimeout: Integer;

begin
  Result:=IOTimeout;
  if Result<=0 then
    Result:=MaxInt;
end;


function TFPHTTP3Client.HandlesEventstream: Boolean;

begin
  Result:=not FH3Active and inherited HandlesEventstream;
end;


// Origin key of aURI: lowercase host and port.
function OriginOf(const aURI: TURI): String;

var
  lPort: Word;

begin
  lPort:=aURI.Port;
  if lPort=0 then
    lPort:=DefaultHttpsPort;
  Result:=LowerCase(aURI.Host)+':'+IntToStr(lPort);
end;


procedure TFPHTTP3Client.RecordAltSvc(const aURI: TURI);

var
  lValue, lLine: String;
  lFound: Boolean;

begin
  lValue:='';
  lFound:=False;
  for lLine in ResponseHeaders do
    if SameText(Trim(Copy(lLine,1,Pos(':',lLine)-1)),'Alt-Svc') then
      begin
      if lFound then
        lValue:=lValue+', ';
      lValue:=lValue+Trim(Copy(lLine,Pos(':',lLine)+1,Length(lLine)));
      lFound:=True;
      end;
  if lFound then
    Pool.AltSvcCache.Update(OriginOf(aURI),aURI.Host,lValue);
end;


procedure TFPHTTP3Client.DoMethod(const AMethod, AURL: String; Stream: TStream;
  const AllowedResponseCodes: array of Integer);

var
  lURI: TURI;
  lHttps: Boolean;
  lEntry: TH3AltSvc;
  lPort: Word;

begin
  lURI:=ParseURI(AURL,False);
  lHttps:=LowerCase(lURI.Protocol)='https';
  FUsedHTTP3:=False;
  if FDiscovery=h3dExplicitOnly then
    begin
    if not lHttps then
      raise EHTTPClient.CreateFmt('HTTP/3 needs an https URL: %s',[AURL]);
    if ProxyActive or (UnixSocketPath<>'') then
      raise EHTTPClient.Create('HTTP/3 cannot use a proxy or a Unix socket');
    lPort:=lURI.Port;
    if lPort=0 then
      lPort:=DefaultHttpsPort;
    DoH3Method(AMethod,lURI,Stream,AllowedResponseCodes,lURI.Host,lPort);
    Exit;
    end;
  if lHttps and not ProxyActive and (UnixSocketPath='') and Pool.AltSvcCache.Lookup(OriginOf(lURI),lEntry) then
    try
      DoH3Method(AMethod,lURI,Stream,AllowedResponseCodes,lEntry.Host,lEntry.Port);
      Exit;
    except
      on EHTTP3Connect do
        Pool.AltSvcCache.MarkBroken(OriginOf(lURI));
    end;
  FUsedHTTP3:=False;
  inherited DoMethod(AMethod,AURL,Stream,AllowedResponseCodes);
  if lHttps then
    RecordAltSvc(lURI);
end;


procedure TFPHTTP3Client.DoH3Method(const AMethod: String; const aURI: TURI; Stream: TStream;
  const AllowedResponseCodes: array of Integer; const aHost: String; aPort: Word);

var
  lAttempt: Integer;
  lRepeat, lEarly: Boolean;
  lKey: String;

begin
  FPrepared.Clear;
  lKey:=OriginOf(aURI)+'|'+LowerCase(aHost)+':'+IntToStr(aPort);
  lAttempt:=0;
  repeat
    ResetResponse;
    lEarly:=FEnableEarlyData and (lAttempt=0) and IsSafeMethod(AMethod);
    FH3Connection:=Pool.Acquire(lKey,aHost,aPort,TLSConfig(aURI.Host),ConnectTimeout,lEarly);
    try
      if not lEarly and not FH3Connection.Connection.WaitHandshake(ConnectTimeout) then
        raise EHTTP3Connect.CreateFmt('HTTP/3 handshake with %s:%d failed',[aHost,aPort]);
      FUsedHTTP3:=True;
      lRepeat:=RunH3Request(AMethod,aURI,Stream,AllowedResponseCodes);
    finally
      Pool.Release(FH3Connection);
      FH3Connection:=nil;
    end;
    Inc(lAttempt);
  until not lRepeat or (lAttempt>1);
  if lRepeat then
    raise EHTTPClient.Create('HTTP/3 request rejected by the server');
end;


function TFPHTTP3Client.RunH3Request(const AMethod: String; const aURI: TURI; Stream: TStream;
  const AllowedResponseCodes: array of Integer): Boolean;

var
  lCode: QWord;
  lMessage: String;

begin
  Result:=False;
  lCode:=0;
  FH3Stream:=FH3Connection.OpenRequest(StreamTimeout);
  FH3Stream.Timeout:=StreamTimeout;
  FEarlyStream:=not FH3Connection.HandshakeDone;
  FInBuffer:=nil;
  FInPos:=0;
  FDataLeft:=0;
  FFinished:=False;
  FH3Active:=True;
  try
    try
      SendRequest(AMethod,aURI);
      ReadResponse(Stream,AllowedResponseCodes,CompareText(AMethod,'HEAD')=0);
      if not FFinished then
        FH3Connection.StopReading(FH3Stream,H3_NO_ERROR);
    except
      on EH3TooEarly do
        begin
        FH3Connection.StopReading(FH3Stream,H3_REQUEST_CANCELLED);
        Result:=FH3Connection.Connection.WaitHandshake(ConnectTimeout);
        end;
      on E: EHTTP3Error do
        begin
        lCode:=E.ErrorCode;
        lMessage:=E.Message;
        if lCode=H3_MESSAGE_ERROR then
          FH3Connection.StopReading(FH3Stream,H3_MESSAGE_ERROR);
        end;
      on E: EQuicStreamError do
        begin
        Result:=E.IsReset and (E.ResetCode=H3_REQUEST_REJECTED);
        if not Result then
          raise EHTTPClientSocket.Create(E.Message);
        end;
    end;
  finally
    FH3Active:=False;
    FreeAndNil(FH3Stream);
    FH3Connection.Poll;
  end;
  if lCode=H3_MESSAGE_ERROR then
    raise EHTTPClient.CreateFmt('Malformed HTTP/3 response: %s',[lMessage]);
  if lCode<>0 then
    begin
    FH3Connection.CloseWithError(lCode,lMessage);
    raise EHTTPClient.CreateFmt('HTTP/3 error %d: %s',[lCode,lMessage]);
    end;
end;


procedure TFPHTTP3Client.SendRequest(const AMethod: String; URI: TURI);

var
  lFields: TH3Fields;
  lLine, lName, lValue, lAuthority: String;
  lColon: Integer;
  lFrame: TBytes;

begin
  if not FH3Active then
    begin
    inherited SendRequest(AMethod,URI);
    Exit;
    end;
  if FPrepared.Count=0 then
    PrepareRequestHeaders(AMethod,URI,FPrepared);
  lAuthority:='';
  lFields:=nil;
  for lLine in FPrepared do
    begin
    lColon:=Pos(':',lLine);
    lName:=LowerCase(Trim(Copy(lLine,1,lColon-1)));
    lValue:=Trim(Copy(lLine,lColon+1,Length(lLine)));
    if lName='host' then
      lAuthority:=lValue
    else if not IsConnectionField(lName) and ((lName<>'te') or (lValue='trailers')) then
      Insert(H3Field(lName,lValue),lFields,Length(lFields));
    end;
  lFields:=Concat([H3Field(':method',UpperCase(AMethod)),H3Field(':scheme','https'),
    H3Field(':authority',lAuthority),H3Field(':path',GetServerURL(URI))],lFields);
  lFrame:=H3EncodeFrame(H3_FRAME_HEADERS,QpackEncodeFieldSection(lFields));
  FH3Stream.WriteBuffer(lFrame[0],Length(lFrame));
  WriteRequestBody;
  FH3Stream.Finish;
end;


function TFPHTTP3Client.WriteToSocket(const Buffer; Count: Longint): Longint;

var
  lFrame: TBytes;

begin
  if not FH3Active then
    Exit(inherited WriteToSocket(Buffer,Count));
  lFrame:=H3EncodeFrame(H3_FRAME_DATA,QuicBytesOf(@Buffer,Count));
  FH3Stream.WriteBuffer(lFrame[0],Length(lFrame));
  Result:=Count;
end;


function TFPHTTP3Client.Fill: Boolean;

var
  lCount: Integer;

begin
  if FInPos>=Length(FInBuffer) then
    begin
    SetLength(FInBuffer,ReadChunk);
    lCount:=FH3Stream.Read(FInBuffer[0],ReadChunk);
    SetLength(FInBuffer,lCount);
    FInPos:=0;
    end;
  Result:=FInPos<Length(FInBuffer);
end;


function TFPHTTP3Client.ReadBytes(aCount: QWord): TBytes;

var
  lCount: Integer;

begin
  Result:=nil;
  while QWord(Length(Result))<aCount do
    begin
    if not Fill then
      raise EHTTP3Error.CreateCode(H3_FRAME_ERROR,'Stream ended inside a frame');
    lCount:=Length(FInBuffer)-FInPos;
    if QWord(lCount)>aCount-QWord(Length(Result)) then
      lCount:=aCount-QWord(Length(Result));
    Result:=Concat(Result,Copy(FInBuffer,FInPos,lCount));
    Inc(FInPos,lCount);
    end;
end;


function TFPHTTP3Client.TakeVarInt(out aValue: QWord): Boolean;

var
  lBytes: TBytes;

begin
  aValue:=0;
  Result:=Fill;
  if not Result then
    Exit;
  lBytes:=ReadBytes(1 shl (FInBuffer[FInPos] shr 6));
  H3TakeVarInt(lBytes,aValue);
end;


function TFPHTTP3Client.NextFrame(out aType, aLength: QWord): Boolean;

begin
  aLength:=0;
  Result:=TakeVarInt(aType);
  if not Result then
    begin
    FFinished:=True;
    Exit;
    end;
  if not TakeVarInt(aLength) then
    raise EHTTP3Error.CreateCode(H3_FRAME_ERROR,'Stream ended inside a frame');
end;


function TFPHTTP3Client.ReadFieldSection(aLength: QWord): TH3Fields;

begin
  if aLength>FMaxFieldSectionSize then
    raise EHTTP3Error.CreateCode(H3_MESSAGE_ERROR,'Response field section too large');
  Result:=QpackDecodeFieldSection(ReadBytes(aLength),FMaxFieldSectionSize);
end;


function TFPHTTP3Client.ReadResponseHeaders: Integer;

var
  lType, lLength: QWord;
  lFields: TH3Fields;
  lField: TH3Field;

begin
  if not FH3Active then
    Exit(inherited ReadResponseHeaders);
  repeat
    if not NextFrame(lType,lLength) then
      raise EHTTP3Error.CreateCode(H3_MESSAGE_ERROR,'Response without HEADERS');
    case lType of
      H3_FRAME_HEADERS:
        begin
        lFields:=ReadFieldSection(lLength);
        H3ValidateResponseFields(lFields,False);
        Result:=StrToInt(lFields[0].Value);
        end;
      H3_FRAME_PUSH_PROMISE:
        raise EHTTP3Error.CreateCode(H3_ID_ERROR,'PUSH_PROMISE without MAX_PUSH_ID');
      H3_FRAME_DATA,
      H3_FRAME_SETTINGS,
      H3_FRAME_GOAWAY,
      H3_FRAME_MAX_PUSH_ID,
      H3_FRAME_CANCEL_PUSH,
      $02, $06, $08, $09:
        raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Frame not allowed before the response HEADERS');
    else
      ReadBytes(lLength);
      Result:=0;
    end;
  until Result>=200;
  if (Result=425) and FEarlyStream then
    raise EH3TooEarly.Create('Too early');
  ParseStatusLine('HTTP/3 '+IntToStr(Result)+' '+GetHTTPStatusText(Result));
  for lField in lFields do
    if lField.Name[1]<>':' then
      AddResponseHeader(lField.Name+': '+lField.Value);
end;


function TFPHTTP3Client.ReadFromSocket(var Buffer; Count: Longint): Longint;

var
  lType, lLength: QWord;

begin
  if not FH3Active then
    Exit(inherited ReadFromSocket(Buffer,Count));
  while FDataLeft=0 do
    begin
    if FFinished or not NextFrame(lType,lLength) then
      Exit(0);
    case lType of
      H3_FRAME_DATA:
        FDataLeft:=lLength;
      H3_FRAME_HEADERS:
        begin
        H3ValidateResponseFields(ReadFieldSection(lLength),True);
        if NextFrame(lType,lLength) then
          raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Frame after the trailers');
        end;
      H3_FRAME_PUSH_PROMISE:
        raise EHTTP3Error.CreateCode(H3_ID_ERROR,'PUSH_PROMISE without MAX_PUSH_ID');
      H3_FRAME_SETTINGS,
      H3_FRAME_GOAWAY,
      H3_FRAME_MAX_PUSH_ID,
      H3_FRAME_CANCEL_PUSH,
      $02, $06, $08, $09:
        raise EHTTP3Error.CreateCode(H3_FRAME_UNEXPECTED,'Frame not allowed in a response');
    else
      ReadBytes(lLength);
    end;
    end;
  if not Fill then
    raise EHTTP3Error.CreateCode(H3_FRAME_ERROR,'Stream ended inside a DATA frame');
  Result:=Length(FInBuffer)-FInPos;
  if Result>Count then
    Result:=Count;
  if QWord(Result)>FDataLeft then
    Result:=FDataLeft;
  Move(FInBuffer[FInPos],Buffer,Result);
  Inc(FInPos,Result);
  Dec(FDataLeft,Result);
end;


end.
