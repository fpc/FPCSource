{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2003 by the Free Pascal development team

    Interfaces between the QUIC connection and a TLS 1.3 handshake implementation (RFC 9001 section 4),
    and the registry of TLS backends.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpQuic.TLS;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, FpQuic.Consts, FpQuic.Crypto;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, FpQuic.Consts, FpQuic.Crypto;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Error raised by a TLS backend, or when no usable backend is available.
  EQuicTLS = class(Exception);

  // Receiver of TLS handshake output; implemented by the QUIC connection.
  IQuicTLSEvents = interface
    // Handshake bytes to send in CRYPTO frames at aLevel.
    procedure TLSSendCrypto(aLevel: TQuicEncryptionLevel; const aData: TBytes);
    // New traffic secret for aLevel; aWrite is True for the sending direction.
    procedure TLSSecret(aLevel: TQuicEncryptionLevel; aWrite: Boolean; aSuite: TQuicCipherSuite;
      const aSecret: TBytes);
    // Transport parameters received from the peer.
    procedure TLSPeerTransportParams(const aParams: TBytes);
    // TLS alert to send; the connection closes with CRYPTO_ERROR + aAlert.
    procedure TLSAlert(aAlert: Byte);
    // 0-RTT traffic secret: the write direction on a client, the read direction on a server.
    procedure TLSEarlySecret(aWrite: Boolean; aSuite: TQuicCipherSuite; const aSecret: TBytes);
    // New session ticket received by a client, to pass to IQuicTLS.Resume of a later connection.
    procedure TLSSessionTicket(const aTicket: TBytes);
  end;

  // TLS 1.3 handshake driven by the QUIC connection; the creator of the implementing object owns it.
  IQuicTLS = interface
    // Starts the handshake with the local transport parameters; a client produces its ClientHello here.
    procedure Start(const aEvents: IQuicTLSEvents; const aTransportParams: TBytes);
    // Passes in-order CRYPTO data received at aLevel.
    procedure ProvideData(aLevel: TQuicEncryptionLevel; const aData: TBytes);
    // True once the handshake is complete.
    function IsComplete: Boolean;
    // Application protocol negotiated with ALPN, empty when none.
    function NegotiatedAlpn: AnsiString;
    // Client, before Start: resumes the session of aTicket. Returns True when 0-RTT data may be sent;
    // aPeerParams then receives the encoded transport parameters the server sent with the ticket.
    function Resume(const aTicket: TBytes; out aPeerParams: TBytes): Boolean;
    // True once the handshake completed with 0-RTT data accepted.
    function EarlyDataAccepted: Boolean;
  end;

  // TLS settings of a QUIC endpoint.
  TQuicTLSConfig = record
    // Application protocols: offered by a client, accepted by a server in order of preference.
    Alpn: array of AnsiString;
    // Client: server name sent with SNI and checked against the certificate when VerifyPeer is set.
    ServerName: AnsiString;
    // Server: PEM certificate chain file and private key file.
    CertificateFile: String;
    PrivateKeyFile: String;
    // Client: verify the server certificate and ServerName against CAFile and CAPath (or the default store when
    // both are empty). False by default: the server certificate is then not checked.
    VerifyPeer: Boolean;
    CAFile: String;
    CAPath: String;
    // TLS 1.3 cipher suites separated by colons, with their IANA names such as TLS_AES_128_GCM_SHA256;
    // empty for the backend default.
    CipherSuites: AnsiString;
    // File receiving the TLS secrets in NSS key log format; empty for none.
    KeyLogFile: String;
    // Server: PEM certificate chain and private key held in memory, used instead of the files when not empty.
    CertificateData: TBytes;
    PrivateKeyData: TBytes;
    // Accept (server) or send (client) 0-RTT data on resumed sessions. An attacker can replay 0-RTT data to
    // another server process or after a restart; accept it only for requests that are safe to repeat.
    EnableEarlyData: Boolean;
  end;

  // TLS session of one connection; descendants implement IQuicTLS with a TLS library.
  TQuicTLSSession = class(TObject, IQuicTLS)
  public
    // Starts the handshake with the local transport parameters.
    procedure Start(const aEvents: IQuicTLSEvents; const aTransportParams: TBytes); virtual; abstract;
    // Passes in-order CRYPTO data received at aLevel.
    procedure ProvideData(aLevel: TQuicEncryptionLevel; const aData: TBytes); virtual; abstract;
    // True once the handshake is complete.
    function IsComplete: Boolean; virtual; abstract;
    // Application protocol negotiated with ALPN, empty when none.
    function NegotiatedAlpn: AnsiString; virtual; abstract;
    // Client, before Start: resumes the session of aTicket; True when 0-RTT data may be sent.
    function Resume(const aTicket: TBytes; out aPeerParams: TBytes): Boolean; virtual; abstract;
    // True once the handshake completed with 0-RTT data accepted.
    function EarlyDataAccepted: Boolean; virtual; abstract;
  end;

  // TLS settings and library state shared by all sessions of one endpoint role.
  TQuicTLSContext = class
  private
    FIsServer: Boolean;
    FConfig: TQuicTLSConfig;
  public
    // Keeps the settings; raises EQuicTLS when a client sets VerifyPeer without a ServerName.
    constructor Create(aIsServer: Boolean; const aConfig: TQuicTLSConfig); virtual;
    // Creates the TLS session of one connection; the caller owns it and the context must outlive it.
    function CreateSession: TQuicTLSSession; virtual; abstract;
    // True for a server context.
    property IsServer: Boolean read FIsServer;
    // Settings of the context.
    property Config: TQuicTLSConfig read FConfig;
  end;

  // A TLS library providing QUIC TLS sessions and packet protection ciphers.
  TQuicTLSBackend = class
  protected
    // Creates the context of the backend; the library is loaded.
    function DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext; virtual; abstract;
  public
    // Name of the backend, such as OpenSSL or GnuTLS.
    function Name: String; virtual; abstract;
    // Loads the library under its default name unless it is loaded already; True when it has the QUIC TLS API.
    function Load: Boolean; virtual; abstract;
    // Cipher factory of the backend, owned by the backend; the library must be loaded.
    function CipherFactory: IQuicCipherFactory; virtual; abstract;
    // Creates a context; raises EQuicTLS when the library cannot be loaded or the settings are invalid.
    function CreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext;
  end;

// Registers aBackend, which the registry then owns, and makes it the default backend.
procedure QuicRegisterTLSBackend(aBackend: TQuicTLSBackend);

// Removes aBackend from the registry, which no longer owns it; the previously registered backend becomes the default
// when aBackend was the default.
procedure QuicUnregisterTLSBackend(aBackend: TQuicTLSBackend);

// Registered backend named aName (case-insensitive), or nil.
function QuicFindTLSBackend(const aName: String): TQuicTLSBackend;

// Default backend: the last registered or selected one; raises EQuicTLS when no backend is registered.
function QuicDefaultTLSBackend: TQuicTLSBackend;

// Makes the registered backend named aName the default; raises EQuicTLS when there is none.
procedure QuicSetDefaultTLSBackend(const aName: String);

// Appends aLine and a line feed to the key log file aFileName, creating the file when needed.
procedure QuicAppendKeyLog(const aFileName: String; const aLine: AnsiString);

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes;
{$ENDIF FPC_DOTTEDUNITS}

var
  GBackends: array of TQuicTLSBackend;
  GDefault: TQuicTLSBackend;

{ TQuicTLSContext }

constructor TQuicTLSContext.Create(aIsServer: Boolean; const aConfig: TQuicTLSConfig);

begin
  if not aIsServer and aConfig.VerifyPeer and (aConfig.ServerName='') then
    raise EQuicTLS.Create('VerifyPeer needs a ServerName');
  FIsServer:=aIsServer;
  FConfig:=aConfig;
end;


{ TQuicTLSBackend }

function TQuicTLSBackend.CreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext;

begin
  if not Load then
    raise EQuicTLS.CreateFmt('The %s library cannot be loaded or has no QUIC TLS support',[Name]);
  Result:=DoCreateContext(aIsServer,aConfig);
end;


procedure QuicRegisterTLSBackend(aBackend: TQuicTLSBackend);

begin
  Insert(aBackend,GBackends,Length(GBackends));
  GDefault:=aBackend;
end;


procedure QuicUnregisterTLSBackend(aBackend: TQuicTLSBackend);

var
  lIndex: Integer;

begin
  for lIndex:=High(GBackends) downto 0 do
    if GBackends[lIndex]=aBackend then
      Delete(GBackends,lIndex,1);
  if GDefault<>aBackend then
    Exit;
  GDefault:=nil;
  if Length(GBackends)>0 then
    GDefault:=GBackends[High(GBackends)];
end;


function QuicFindTLSBackend(const aName: String): TQuicTLSBackend;

var
  lBackend: TQuicTLSBackend;

begin
  for lBackend in GBackends do
    if SameText(lBackend.Name,aName) then
      Exit(lBackend);
  Result:=nil;
end;


function QuicDefaultTLSBackend: TQuicTLSBackend;

begin
  if GDefault=nil then
    raise EQuicTLS.Create('No QUIC TLS backend: add FpQuic.Native, FpQuic.OpenSSL or FpQuic.GnuTLS to the uses clause');
  Result:=GDefault;
end;


procedure QuicSetDefaultTLSBackend(const aName: String);

var
  lBackend: TQuicTLSBackend;

begin
  lBackend:=QuicFindTLSBackend(aName);
  if lBackend=nil then
    raise EQuicTLS.CreateFmt('No QUIC TLS backend named %s',[aName]);
  GDefault:=lBackend;
end;


procedure QuicAppendKeyLog(const aFileName: String; const aLine: AnsiString);

var
  lFile: TFileStream;
  lText: AnsiString;

begin
  if FileExists(aFileName) then
    begin
    lFile:=TFileStream.Create(aFileName,fmOpenWrite or fmShareDenyNone);
    lFile.Seek(0,soEnd);
    end
  else
    lFile:=TFileStream.Create(aFileName,fmCreate);
  try
    lText:=aLine+#10;
    lFile.WriteBuffer(lText[1],Length(lText));
  finally
    lFile.Free;
  end;
end;


// Frees the registered backends.
procedure FreeBackends;

var
  lBackend: TQuicTLSBackend;

begin
  for lBackend in GBackends do
    lBackend.Free;
  GBackends:=nil;
  GDefault:=nil;
end;


finalization
  FreeBackends;
end.
