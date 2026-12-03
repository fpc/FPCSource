{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    GnuTLS 3.7+ backend for QUIC: packet protection ciphers and the GnuTLS QUIC handshake API.
    Using the unit registers the backend.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpQuic.GnuTLS;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, System.SyncObjs, Api.GnuTls, FpQuic.Consts, FpQuic.Buffers, FpQuic.Crypto,
  FpQuic.TLS;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, SyncObjs, gnutls, FpQuic.Consts, FpQuic.Buffers, FpQuic.Crypto, FpQuic.TLS;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Error raised when GnuTLS fails or lacks the required functionality.
  EQuicGnuTLS = class(EQuicTLS);

  // AEAD cipher implemented with a GnuTLS AEAD cipher handle.
  TQuicGnuTLSAead = class(TQuicAead)
  private
    FHandle: Tgnutls_aead_cipher_hd_t;
  public
    // Creates the AEAD of aSuite with key aKey.
    constructor Create(aSuite: TQuicCipherSuite; const aKey: TBytes);
    destructor Destroy; override;
    // Encrypts aData into aOut followed by the tag.
    procedure Seal(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
      aOut: PByte); override;
    // Decrypts and authenticates aData (ciphertext and tag) into aOut.
    function Open(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
      aOut: PByte): Boolean; override;
  end;

  // Header protection with AES (one CBC block with a zero IV) or ChaCha20 with a 32-bit counter.
  TQuicGnuTLSHeaderProtection = class(TQuicHeaderProtection)
  private
    FHandle: Tgnutls_cipher_hd_t;
    FChaCha: Boolean;
  public
    // Creates the header protection cipher of aSuite with key aKey.
    constructor Create(aSuite: TQuicCipherSuite; const aKey: TBytes);
    destructor Destroy; override;
    // Computes the 5-byte mask from a 16-byte sample.
    procedure Mask(aSample: PByte; out aMask: TQuicHPMask); override;
  end;

  // Cipher factory creating GnuTLS based cipher objects.
  TQuicGnuTLSCipherFactory = class(TObject, IQuicCipherFactory)
  public
    // Creates a GnuTLS AEAD.
    function CreateAead(aSuite: TQuicCipherSuite; const aKey: TBytes): TQuicAead;
    // Creates a GnuTLS header protection cipher.
    function CreateHeaderProtection(aSuite: TQuicCipherSuite; const aKey: TBytes): TQuicHeaderProtection;
  end;

  // GnuTLS credentials, priorities, session ticket key and 0-RTT anti-replay state shared by all sessions of one
  // endpoint role.
  TQuicGnuTLSContext = class(TQuicTLSContext)
  private
    FCredentials: Tgnutls_certificate_credentials_t;
    FPriority: Tgnutls_priority_t;
    FAlpnNames: array of AnsiString;
    FAlpn: array of Tgnutls_datum_t;
    FTicketKey: Tgnutls_datum_t;
    FAntiReplay: Tgnutls_anti_replay_t;
    FLock: TCriticalSection;
    FReplayKeys: array of record
      Key: AnsiString;
      Expires: Int64;
    end;
    FEarlyParams: TBytes;
    procedure LoadCertificate;
    procedure LoadTrust;
  public
    // Creates the context; raises EQuicTLS when the settings are invalid or certificates cannot be loaded.
    constructor Create(aIsServer: Boolean; const aConfig: TQuicTLSConfig); override;
    destructor Destroy; override;
    // Creates a TQuicGnuTLSTLS session.
    function CreateSession: TQuicTLSSession; override;
    // Records aKey until aExpires (Unix time) and forgets expired keys; False when aKey is recorded already.
    function AddReplayKey(const aKey: AnsiString; aExpires: Int64): Boolean;
    // True when the 0-RTT limits of the server transport parameters aParams equal those of the first parameters
    // passed to this function.
    function EarlyParamsMatch(const aParams: TBytes): Boolean;
  end;

  // TLS 1.3 session using the GnuTLS QUIC handshake functions; 0-RTT needs GnuTLS 3.7.2 or later.
  TQuicGnuTLSTLS = class(TQuicTLSSession)
  private
    FContext: TQuicGnuTLSContext;
    FSession: Tgnutls_session_t;
    FServerName: AnsiString;
    FEvents: IQuicTLSEvents;
    FParams: TBytes;
    FPeerParams: TBytes;
    FHavePeerParams: Boolean;
    FComplete: Boolean;
    FError: TObject;
    FEarlyUntil: Int64;
    procedure Setup(aEarly: Boolean);
    procedure Handshake;
    procedure RaiseError;
    procedure Abort(aError: Longint);
    function Fail: Longint;
  public
    // Creates a session using aContext, which must outlive the session.
    constructor Create(aContext: TQuicGnuTLSContext);
    destructor Destroy; override;
    // Starts the handshake; raises the first exception raised by an event handler or the key log.
    procedure Start(const aEvents: IQuicTLSEvents; const aTransportParams: TBytes); override;
    // Passes received CRYPTO data to GnuTLS; raises the first exception raised by an event handler or the key log.
    procedure ProvideData(aLevel: TQuicEncryptionLevel; const aData: TBytes); override;
    // True once the handshake is complete.
    function IsComplete: Boolean; override;
    // Negotiated application protocol.
    function NegotiatedAlpn: AnsiString; override;
    // Resumes the session of a ticket received with TLSSessionTicket; True when 0-RTT data may be sent.
    function Resume(const aTicket: TBytes; out aPeerParams: TBytes): Boolean; override;
    // True once the handshake completed with 0-RTT data accepted.
    function EarlyDataAccepted: Boolean; override;
  end;

  // The GnuTLS TLS backend, registered under the name GnuTLS.
  TQuicGnuTLSBackend = class(TQuicTLSBackend)
  private
    FFactory: TQuicGnuTLSCipherFactory;
  protected
    // Creates a TQuicGnuTLSContext.
    function DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext; override;
  public
    destructor Destroy; override;
    // Returns GnuTLS.
    function Name: String; override;
    // Calls QuicInitGnuTLS with the default library name unless it succeeded before.
    function Load: Boolean; override;
    // Shared TQuicGnuTLSCipherFactory.
    function CipherFactory: IQuicCipherFactory; override;
  end;

// Loads GnuTLS from aLibrary (empty: default name) and checks for the QUIC handshake functions of GnuTLS 3.7.
function QuicInitGnuTLS(const aLibrary: String = ''): Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.DateUtils, FpQuic.TransportParams;
{$ELSE FPC_DOTTEDUNITS}
uses
  DateUtils, FpQuic.TransportParams;
{$ENDIF FPC_DOTTEDUNITS}

const
  GNUTLS_HOOK_BOTH = -1;
  GNUTLS_HOOK_PRE = 0;
  TicketAgeMargin = 60;
  QUIC_TRANSPORT_PARAMETERS_EXT = $39;
  EARLY_DATA_EXT = 42;
  MISSING_EXTENSION_ALERT = 109;
  AeadCiphers: array[TQuicCipherSuite] of Tgnutls_cipher_algorithm_t =
    (GNUTLS_CIPHER_AES_128_GCM,GNUTLS_CIPHER_AES_256_GCM,GNUTLS_CIPHER_CHACHA20_POLY1305);
  HPCiphers: array[TQuicCipherSuite] of Tgnutls_cipher_algorithm_t =
    (GNUTLS_CIPHER_AES_128_CBC,GNUTLS_CIPHER_AES_256_CBC,GNUTLS_CIPHER_CHACHA20_32);
  GnuLevels: array[TQuicEncryptionLevel] of Tgnutls_record_encryption_level_t =
    (GNUTLS_ENCRYPTION_LEVEL_INITIAL,GNUTLS_ENCRYPTION_LEVEL_HANDSHAKE,GNUTLS_ENCRYPTION_LEVEL_APPLICATION);
  QuicLevels: array[GNUTLS_ENCRYPTION_LEVEL_INITIAL..GNUTLS_ENCRYPTION_LEVEL_APPLICATION] of TQuicEncryptionLevel =
    (qelInitial,qelApplication,qelHandshake,qelApplication);
  SuiteNames: array[0..3] of AnsiString =
    ('TLS_AES_128_GCM_SHA256','TLS_AES_256_GCM_SHA384','TLS_CHACHA20_POLY1305_SHA256','TLS_AES_128_CCM_SHA256');
  SuiteCiphers: array[0..3] of AnsiString = ('AES-128-GCM','AES-256-GCM','CHACHA20-POLY1305','AES-128-CCM');
  ZeroBlock: array[0..15] of Byte = (0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);

var
  GLoaded: Boolean;

// Raises EQuicGnuTLS with aMessage when aResult is a GnuTLS error code.
procedure CheckGnuTLS(aResult: Longint; const aMessage: String);

begin
  if aResult<0 then
    raise EQuicGnuTLS.Create(aMessage+': '+String(AnsiString(gnutls_strerror(aResult))));
end;


// Returns a datum pointing to aBytes.
function Datum(const aBytes: TBytes): Tgnutls_datum_t;

begin
  Result.data:=PByte(aBytes);
  Result.size:=Length(aBytes);
end;


function QuicInitGnuTLS(const aLibrary: String): Boolean;

begin
  Result:=TryLoadGnuTLS(aLibrary) and GnuTLSHasQUIC;
  GLoaded:=Result;
end;


// True when the loaded GnuTLS library has the functions needed for 0-RTT (GnuTLS 3.7.2 and later).
function GnuTLSHasEarlyData: Boolean;

begin
  Result:=Assigned(gnutls_early_cipher_get) and Assigned(gnutls_anti_replay_set_add_function);
end;


// Current time in seconds since 1970, UTC.
function UnixNow: Int64;

begin
  Result:=DateTimeToUnix(Now,False);
end;


// Maps a TLS 1.3 AEAD cipher to a QUIC cipher suite; raises EQuicGnuTLS for other ciphers.
function SuiteOf(aCipher: Tgnutls_cipher_algorithm_t): TQuicCipherSuite;

var
  lSuite: TQuicCipherSuite;

begin
  for lSuite:=Low(TQuicCipherSuite) to High(TQuicCipherSuite) do
    if AeadCiphers[lSuite]=aCipher then
      Exit(lSuite);
  raise EQuicGnuTLS.Create('Cipher suite '+String(AnsiString(gnutls_cipher_get_name(aCipher)))+
    ' is not supported by QUIC');
end;


// Unix time until which the NewSessionTicket message body aMessage allows QUIC 0-RTT, or 0 when it does not.
function TicketEarlyUntil(aMessage: Pgnutls_datum_t): Int64;

var
  lReader: TQuicReader;
  lLifetime: Cardinal;
  lType: Word;
  lExtension: TBytes;

begin
  Result:=0;
  lReader.Init(aMessage^.data,aMessage^.size);
  lLifetime:=lReader.ReadUInt32;
  lReader.Skip(4);
  lReader.Skip(lReader.ReadByte);
  lReader.Skip(lReader.ReadUInt16);
  lReader.Skip(2);
  while not lReader.EOF do
    begin
    lType:=lReader.ReadUInt16;
    lExtension:=lReader.ReadBytes(lReader.ReadUInt16);
    if (lType=EARLY_DATA_EXT) and (QuicBytesToHex(lExtension)='ffffffff') then
      Result:=UnixNow+lLifetime-TicketAgeMargin;
    end;
end;


// Converts colon separated IANA TLS 1.3 cipher suite names to GnuTLS priority elements; QUIC suites when empty.
function CipherPriorities(const aSuites: AnsiString): AnsiString;

var
  lRest, lName: AnsiString;
  lIndex, lFound, lColon: Integer;

begin
  if aSuites='' then
    Exit('+AES-128-GCM:+AES-256-GCM:+CHACHA20-POLY1305');
  Result:='';
  lRest:=aSuites+':';
  repeat
    lColon:=Pos(':',lRest);
    lName:=Copy(lRest,1,lColon-1);
    Delete(lRest,1,lColon);
    lFound:=-1;
    for lIndex:=Low(SuiteNames) to High(SuiteNames) do
      if SuiteNames[lIndex]=lName then
        lFound:=lIndex;
    if lFound<0 then
      raise EQuicGnuTLS.Create('Invalid cipher suites');
    Result:=Result+':+'+SuiteCiphers[lFound];
  until lRest='';
  Delete(Result,1,1);
end;


// Returns aData, or the contents of aFileName when aData is empty and the file exists.
function PEMData(const aData: TBytes; const aFileName: String): TBytes;

var
  lFile: TFileStream;

begin
  Result:=aData;
  if (Length(Result)>0) or not FileExists(aFileName) then
    Exit;
  lFile:=TFileStream.Create(aFileName,fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result,lFile.Size);
    lFile.ReadBuffer(Result[0],Length(Result));
  finally
    lFile.Free;
  end;
end;


{ TQuicGnuTLSAead }

constructor TQuicGnuTLSAead.Create(aSuite: TQuicCipherSuite; const aKey: TBytes);

var
  lKey: Tgnutls_datum_t;

begin
  lKey:=Datum(aKey);
  CheckGnuTLS(gnutls_aead_cipher_init(Pgnutls_aead_cipher_hd_t(@FHandle),AeadCiphers[aSuite],@lKey),'AEAD init failed');
end;


destructor TQuicGnuTLSAead.Destroy;

begin
  gnutls_aead_cipher_deinit(FHandle);
  inherited Destroy;
end;


procedure TQuicGnuTLSAead.Seal(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte;
  aDataLen: Integer; aOut: PByte);

var
  lLength: Tsize_t;

begin
  lLength:=aDataLen+QUIC_AEAD_TAG_LENGTH;
  CheckGnuTLS(gnutls_aead_cipher_encrypt(FHandle,@aNonce[0],SizeOf(aNonce),aAD,aADLen,QUIC_AEAD_TAG_LENGTH,
    aData,aDataLen,aOut,@lLength),'AEAD encryption failed');
end;


function TQuicGnuTLSAead.Open(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte;
  aDataLen: Integer; aOut: PByte): Boolean;

var
  lLength: Tsize_t;

begin
  lLength:=aDataLen-QUIC_AEAD_TAG_LENGTH;
  Result:=gnutls_aead_cipher_decrypt(FHandle,@aNonce[0],SizeOf(aNonce),aAD,aADLen,QUIC_AEAD_TAG_LENGTH,
    aData,aDataLen,aOut,@lLength)=0;
end;


{ TQuicGnuTLSHeaderProtection }

constructor TQuicGnuTLSHeaderProtection.Create(aSuite: TQuicCipherSuite; const aKey: TBytes);

var
  lKey, lIV: Tgnutls_datum_t;

begin
  FChaCha:=aSuite=qcsChaCha20Poly1305;
  lKey:=Datum(aKey);
  lIV.data:=@ZeroBlock[0];
  lIV.size:=SizeOf(ZeroBlock);
  CheckGnuTLS(gnutls_cipher_init(Pgnutls_cipher_hd_t(@FHandle),HPCiphers[aSuite],@lKey,@lIV),
    'Header protection init failed');
end;


destructor TQuicGnuTLSHeaderProtection.Destroy;

begin
  gnutls_cipher_deinit(FHandle);
  inherited Destroy;
end;


procedure TQuicGnuTLSHeaderProtection.Mask(aSample: PByte; out aMask: TQuicHPMask);

var
  lBlock: array[0..15] of Byte;

begin
  FillChar(lBlock,SizeOf(lBlock),0);
  if FChaCha then
    begin
    gnutls_cipher_set_iv(FHandle,aSample,16);
    CheckGnuTLS(gnutls_cipher_encrypt2(FHandle,@ZeroBlock[0],5,@lBlock[0],5),'Header protection failed');
    end
  else
    begin
    gnutls_cipher_set_iv(FHandle,@ZeroBlock[0],16);
    CheckGnuTLS(gnutls_cipher_encrypt2(FHandle,aSample,16,@lBlock[0],16),'Header protection failed');
    end;
  Move(lBlock[0],aMask[0],5);
end;


{ TQuicGnuTLSCipherFactory }

function TQuicGnuTLSCipherFactory.CreateAead(aSuite: TQuicCipherSuite; const aKey: TBytes): TQuicAead;

begin
  Result:=TQuicGnuTLSAead.Create(aSuite,aKey);
end;


function TQuicGnuTLSCipherFactory.CreateHeaderProtection(aSuite: TQuicCipherSuite;
  const aKey: TBytes): TQuicHeaderProtection;

begin
  Result:=TQuicGnuTLSHeaderProtection.Create(aSuite,aKey);
end;


// Returns the TLS session object attached to aSession.
function SessionOf(aSession: Tgnutls_session_t): TQuicGnuTLSTLS;

begin
  Result:=TQuicGnuTLSTLS(gnutls_session_get_ptr(aSession));
end;


// GnuTLS callback: handshake bytes to send at aLevel.
function CbHandshakeRead(aSession: Tgnutls_session_t; aLevel: Tgnutls_record_encryption_level_t;
  aType: Tgnutls_handshake_description_t; aData: Pointer; aSize: Tsize_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;

begin
  lTLS:=SessionOf(aSession);
  try
    lTLS.FEvents.TLSSendCrypto(QuicLevels[aLevel],QuicBytesOf(aData,aSize));
    Result:=0;
  except
    Result:=lTLS.Fail;
  end;
end;


// GnuTLS callback: the traffic secrets of aLevel; either may be nil.
function CbSecret(aSession: Tgnutls_session_t; aLevel: Tgnutls_record_encryption_level_t; aRead, aWrite: Pointer;
  aSize: Tsize_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;
  lSuite: TQuicCipherSuite;

begin
  lTLS:=SessionOf(aSession);
  try
    if aLevel=GNUTLS_ENCRYPTION_LEVEL_EARLY then
      begin
      lSuite:=SuiteOf(gnutls_early_cipher_get(aSession));
      if aWrite<>nil then
        lTLS.FEvents.TLSEarlySecret(True,lSuite,QuicBytesOf(aWrite,aSize))
      else
        lTLS.FEvents.TLSEarlySecret(False,lSuite,QuicBytesOf(aRead,aSize));
      end
    else
      begin
      lSuite:=SuiteOf(gnutls_cipher_get(aSession));
      if aWrite<>nil then
        lTLS.FEvents.TLSSecret(QuicLevels[aLevel],True,lSuite,QuicBytesOf(aWrite,aSize));
      if aRead<>nil then
        lTLS.FEvents.TLSSecret(QuicLevels[aLevel],False,lSuite,QuicBytesOf(aRead,aSize));
      end;
    Result:=0;
  except
    Result:=lTLS.Fail;
  end;
end;


// GnuTLS callback: a TLS alert to send.
function CbAlert(aSession: Tgnutls_session_t; aLevel: Tgnutls_record_encryption_level_t;
  aAlertLevel: Tgnutls_alert_level_t; aAlert: Tgnutls_alert_description_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;

begin
  lTLS:=SessionOf(aSession);
  try
    lTLS.FEvents.TLSAlert(aAlert);
    Result:=0;
  except
    Result:=lTLS.Fail;
  end;
end;


// GnuTLS callback: appends the local transport parameters to the extension data.
function CbParamsSend(aSession: Tgnutls_session_t; aData: Tgnutls_buffer_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;

begin
  lTLS:=SessionOf(aSession);
  Result:=gnutls_buffer_append_data(aData,PByte(lTLS.FParams),Length(lTLS.FParams));
end;


// GnuTLS callback: transport parameters received from the peer.
function CbParamsRecv(aSession: Tgnutls_session_t; aData: PByte; aSize: Tsize_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;

begin
  lTLS:=SessionOf(aSession);
  try
    lTLS.FPeerParams:=QuicBytesOf(aData,aSize);
    lTLS.FHavePeerParams:=True;
    lTLS.FEvents.TLSPeerTransportParams(lTLS.FPeerParams);
    Result:=0;
  except
    Result:=lTLS.Fail;
  end;
end;


// GnuTLS client hook around a NewSessionTicket. Before: keeps the end of its 0-RTT period. After: passes the session,
// the server's transport parameters and the end of the 0-RTT period as a ticket.
function CbNewTicket(aSession: Tgnutls_session_t; aType: DWord; aPost: DWord; aIncoming: DWord;
  aMessage: Pgnutls_datum_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;
  lData: Tgnutls_datum_t;
  lWriter: TQuicWriter;

begin
  lTLS:=SessionOf(aSession);
  Result:=0;
  lData:=Default(Tgnutls_datum_t);
  try
    if aPost=GNUTLS_HOOK_PRE then
      lTLS.FEarlyUntil:=TicketEarlyUntil(aMessage)
    else
      try
        CheckGnuTLS(gnutls_session_get_data2(aSession,@lData),'Cannot export the session');
        lWriter.Init;
        lWriter.WriteVarBytes(QuicBytesOf(lData.data,lData.size));
        lWriter.WriteVarBytes(lTLS.FPeerParams);
        lWriter.WriteVarInt(lTLS.FEarlyUntil);
        lTLS.FEvents.TLSSessionTicket(lWriter.ToBytes);
      finally
        gnutls_free(lData.data);
      end;
  except
    Result:=lTLS.Fail;
  end;
end;


// GnuTLS callback: appends a secret in NSS key log format to the key log file of the session's context.
function CbKeyLog(aSession: Tgnutls_session_t; aLabel: PAnsiChar; aSecret: Pgnutls_datum_t): Longint; cdecl;

var
  lTLS: TQuicGnuTLSTLS;
  lClientRandom, lServerRandom: Tgnutls_datum_t;

begin
  lTLS:=SessionOf(aSession);
  try
    gnutls_session_get_random(aSession,@lClientRandom,@lServerRandom);
    QuicAppendKeyLog(lTLS.FContext.Config.KeyLogFile,AnsiString(aLabel)+' '+
      QuicBytesToHex(QuicBytesOf(lClientRandom.data,lClientRandom.size))+' '+
      QuicBytesToHex(QuicBytesOf(aSecret^.data,aSecret^.size)));
    Result:=0;
  except
    Result:=lTLS.Fail;
  end;
end;


// GnuTLS anti-replay callback: records the key of a ClientHello with 0-RTT data; fails when it was recorded before.
function CbAntiReplayAdd(aPtr: Pointer; aExpires: Ttime_t; aKey, aData: Pgnutls_datum_t): Longint; cdecl;

var
  lKey: AnsiString;

begin
  SetString(lKey,PAnsiChar(aKey^.data),aKey^.size);
  if TQuicGnuTLSContext(aPtr).AddReplayKey(lKey,aExpires) then
    Result:=0
  else
    Result:=GNUTLS_E_DB_ENTRY_EXISTS;
end;


{ TQuicGnuTLSContext }

constructor TQuicGnuTLSContext.Create(aIsServer: Boolean; const aConfig: TQuicTLSConfig);

var
  lPriority: AnsiString;
  lIndex: Integer;

begin
  inherited Create(aIsServer,aConfig);
  FLock:=TCriticalSection.Create;
  lPriority:='NORMAL:-VERS-ALL:+VERS-TLS1.3:-CIPHER-ALL:'+CipherPriorities(aConfig.CipherSuites)+
    ':%DISABLE_TLS13_COMPAT_MODE';
  CheckGnuTLS(gnutls_priority_init(@FPriority,PAnsiChar(lPriority),nil),'Invalid priorities');
  FAlpnNames:=Copy(aConfig.Alpn);
  SetLength(FAlpn,Length(FAlpnNames));
  for lIndex:=0 to High(FAlpnNames) do
    begin
    FAlpn[lIndex].data:=PByte(FAlpnNames[lIndex]);
    FAlpn[lIndex].size:=Length(FAlpnNames[lIndex]);
    end;
  CheckGnuTLS(gnutls_certificate_allocate_credentials(@FCredentials),'Cannot allocate credentials');
  if aIsServer then
    begin
    LoadCertificate;
    CheckGnuTLS(gnutls_session_ticket_key_generate(@FTicketKey),'Cannot create the session ticket key');
    if aConfig.EnableEarlyData and GnuTLSHasEarlyData then
      begin
      CheckGnuTLS(gnutls_anti_replay_init(@FAntiReplay),'Cannot create the anti-replay state');
      gnutls_anti_replay_set_add_function(FAntiReplay,@CbAntiReplayAdd);
      gnutls_anti_replay_set_ptr(FAntiReplay,Self);
      end;
    end
  else if aConfig.VerifyPeer then
    LoadTrust;
end;


procedure TQuicGnuTLSContext.LoadCertificate;

var
  lCert, lKey: TBytes;
  lCertDatum, lKeyDatum: Tgnutls_datum_t;

begin
  lCert:=PEMData(Config.CertificateData,Config.CertificateFile);
  lKey:=PEMData(Config.PrivateKeyData,Config.PrivateKeyFile);
  lCertDatum:=Datum(lCert);
  lKeyDatum:=Datum(lKey);
  if gnutls_certificate_set_x509_key_mem2(FCredentials,@lCertDatum,@lKeyDatum,GNUTLS_X509_FMT_PEM,nil,0)<0 then
    raise EQuicGnuTLS.Create('Cannot load certificate or private key');
end;


procedure TQuicGnuTLSContext.LoadTrust;

var
  lResult: Longint;

begin
  if (Config.CAFile='') and (Config.CAPath='') then
    lResult:=gnutls_certificate_set_x509_system_trust(FCredentials)
  else if Config.CAFile<>'' then
    lResult:=gnutls_certificate_set_x509_trust_file(FCredentials,PAnsiChar(AnsiString(Config.CAFile)),
      GNUTLS_X509_FMT_PEM)
  else
    lResult:=gnutls_certificate_set_x509_trust_dir(FCredentials,PAnsiChar(AnsiString(Config.CAPath)),
      GNUTLS_X509_FMT_PEM);
  if lResult<=0 then
    raise EQuicGnuTLS.Create('Cannot load the CA certificates');
end;


destructor TQuicGnuTLSContext.Destroy;

begin
  if FAntiReplay<>nil then
    gnutls_anti_replay_deinit(FAntiReplay);
  if FTicketKey.data<>nil then
    begin
    gnutls_memset(FTicketKey.data,0,FTicketKey.size);
    gnutls_free(FTicketKey.data);
    end;
  if FCredentials<>nil then
    gnutls_certificate_free_credentials(FCredentials);
  if FPriority<>nil then
    gnutls_priority_deinit(FPriority);
  FLock.Free;
  inherited Destroy;
end;


function TQuicGnuTLSContext.CreateSession: TQuicTLSSession;

begin
  Result:=TQuicGnuTLSTLS.Create(Self);
end;


function TQuicGnuTLSContext.AddReplayKey(const aKey: AnsiString; aExpires: Int64): Boolean;

var
  lIndex: Integer;
  lNow: Int64;

begin
  lNow:=UnixNow;
  FLock.Enter;
  try
    for lIndex:=High(FReplayKeys) downto 0 do
      if FReplayKeys[lIndex].Expires<lNow then
        Delete(FReplayKeys,lIndex,1)
      else if FReplayKeys[lIndex].Key=aKey then
        Exit(False);
    SetLength(FReplayKeys,Length(FReplayKeys)+1);
    FReplayKeys[High(FReplayKeys)].Key:=aKey;
    FReplayKeys[High(FReplayKeys)].Expires:=aExpires;
    Result:=True;
  finally
    FLock.Leave;
  end;
end;


function TQuicGnuTLSContext.EarlyParamsMatch(const aParams: TBytes): Boolean;

var
  lFirst, lCurrent: TQuicTransportParams;

begin
  FLock.Enter;
  try
    if FEarlyParams=nil then
      FEarlyParams:=aParams;
    lFirst:=QuicDecodeTransportParams(FEarlyParams,True);
    lCurrent:=QuicDecodeTransportParams(aParams,True);
    Result:=QuicEarlyParamsCompatible(lFirst,lCurrent) and QuicEarlyParamsCompatible(lCurrent,lFirst);
  finally
    FLock.Leave;
  end;
end;


{ TQuicGnuTLSTLS }

constructor TQuicGnuTLSTLS.Create(aContext: TQuicGnuTLSContext);

begin
  FContext:=aContext;
end;


// Creates the GnuTLS session unless it exists; aEarly enables 0-RTT.
procedure TQuicGnuTLSTLS.Setup(aEarly: Boolean);

var
  lFlags: DWord;

begin
  if FSession<>nil then
    Exit;
  if FContext.IsServer then
    lFlags:=GNUTLS_SERVER
  else
    lFlags:=GNUTLS_CLIENT;
  if aEarly then
    lFlags:=lFlags or GNUTLS_ENABLE_EARLY_DATA or GNUTLS_NO_END_OF_EARLY_DATA;
  CheckGnuTLS(gnutls_init(@FSession,lFlags),'Cannot create a session');
  gnutls_session_set_ptr(FSession,Self);
  CheckGnuTLS(gnutls_priority_set(FSession,FContext.FPriority),'Cannot set the priorities');
  CheckGnuTLS(gnutls_credentials_set(FSession,GNUTLS_CRD_CERTIFICATE,FContext.FCredentials),
    'Cannot set the credentials');
  if Length(FContext.FAlpn)>0 then
    CheckGnuTLS(gnutls_alpn_set_protocols(FSession,@FContext.FAlpn[0],Length(FContext.FAlpn),
      GNUTLS_ALPN_MANDATORY or GNUTLS_ALPN_SERVER_PRECEDENCE),'Cannot set the application protocols');
  gnutls_handshake_set_read_function(FSession,@CbHandshakeRead);
  gnutls_handshake_set_secret_function(FSession,@CbSecret);
  gnutls_alert_set_read_function(FSession,@CbAlert);
  CheckGnuTLS(gnutls_session_ext_register(FSession,'QUIC Transport Parameters',QUIC_TRANSPORT_PARAMETERS_EXT,
    GNUTLS_EXT_TLS,@CbParamsRecv,@CbParamsSend,nil,nil,nil,
    GNUTLS_EXT_FLAG_TLS or GNUTLS_EXT_FLAG_CLIENT_HELLO or GNUTLS_EXT_FLAG_EE),
    'Cannot register the transport parameters extension');
  if FContext.Config.KeyLogFile<>'' then
    gnutls_session_set_keylog_function(FSession,@CbKeyLog);
  if FContext.IsServer then
    begin
    CheckGnuTLS(gnutls_session_ticket_enable_server(FSession,@FContext.FTicketKey),'Cannot enable session tickets');
    if aEarly then
      begin
      CheckGnuTLS(gnutls_record_set_max_early_data_size(FSession,$FFFFFFFF),'Cannot enable 0-RTT');
      gnutls_anti_replay_enable(FSession,FContext.FAntiReplay);
      end;
    end
  else
    begin
    gnutls_handshake_set_hook_function(FSession,GNUTLS_HANDSHAKE_NEW_SESSION_TICKET,GNUTLS_HOOK_BOTH,@CbNewTicket);
    FServerName:=FContext.Config.ServerName;
    if FServerName<>'' then
      CheckGnuTLS(gnutls_server_name_set(FSession,GNUTLS_NAME_DNS,PAnsiChar(FServerName),Length(FServerName)),
        'Invalid server name');
    if FContext.Config.VerifyPeer then
      gnutls_session_set_verify_cert(FSession,PAnsiChar(FServerName),0);
    end;
end;


destructor TQuicGnuTLSTLS.Destroy;

begin
  if FSession<>nil then
    gnutls_deinit(FSession);
  FError.Free;
  inherited Destroy;
end;


// Keeps the exception being handled for RaiseError to raise once GnuTLS returns; returns a GnuTLS error code.
function TQuicGnuTLSTLS.Fail: Longint;

begin
  if FError=nil then
    FError:=TObject(AcquireExceptionObject);
  Result:=GNUTLS_E_INTERNAL_ERROR;
end;


// Raises the exception kept by Fail, if any.
procedure TQuicGnuTLSTLS.RaiseError;

var
  lError: TObject;

begin
  if FError=nil then
    Exit;
  lError:=FError;
  FError:=nil;
  raise lError;
end;


// Sends the alert of the fatal GnuTLS error aError through the alert callback.
procedure TQuicGnuTLSTLS.Abort(aError: Longint);

begin
  gnutls_alert_send_appropriate(FSession,aError);
  RaiseError;
end;


// Continues the handshake; completes it once the peer's transport parameters were received.
procedure TQuicGnuTLSTLS.Handshake;

var
  lResult: Longint;

begin
  lResult:=gnutls_handshake(FSession);
  RaiseError;
  if lResult=0 then
    begin
    FComplete:=FHavePeerParams;
    if not FComplete then
      FEvents.TLSAlert(MISSING_EXTENSION_ALERT);
    end
  else if gnutls_error_is_fatal(lResult)<>0 then
    Abort(lResult);
end;


procedure TQuicGnuTLSTLS.Start(const aEvents: IQuicTLSEvents; const aTransportParams: TBytes);

begin
  FEvents:=aEvents;
  FParams:=aTransportParams;
  if FContext.IsServer then
    Setup((FContext.FAntiReplay<>nil) and FContext.EarlyParamsMatch(aTransportParams))
  else
    begin
    Setup(False);
    Handshake;
    end;
end;


procedure TQuicGnuTLSTLS.ProvideData(aLevel: TQuicEncryptionLevel; const aData: TBytes);

var
  lResult: Longint;

begin
  lResult:=gnutls_handshake_write(FSession,GnuLevels[aLevel],PByte(aData),Length(aData));
  RaiseError;
  if (lResult<0) and (gnutls_error_is_fatal(lResult)<>0) then
    Abort(lResult)
  else if not FComplete then
    Handshake;
end;


function TQuicGnuTLSTLS.IsComplete: Boolean;

begin
  Result:=FComplete;
end;


function TQuicGnuTLSTLS.NegotiatedAlpn: AnsiString;

var
  lProtocol: Tgnutls_datum_t;

begin
  Result:='';
  if gnutls_alpn_get_selected_protocol(FSession,@lProtocol)=0 then
    SetString(Result,PAnsiChar(lProtocol.data),lProtocol.size);
end;


function TQuicGnuTLSTLS.Resume(const aTicket: TBytes; out aPeerParams: TBytes): Boolean;

var
  lReader: TQuicReader;
  lData, lParams: TBytes;
  lEarlyUntil: QWord;

begin
  aPeerParams:=nil;
  try
    lReader.InitBytes(aTicket);
    lData:=lReader.ReadVarBytes;
    lParams:=lReader.ReadVarBytes;
    lEarlyUntil:=lReader.ReadVarInt;
  except
    on EQuicError do
      Exit(False);
  end;
  Result:=FContext.Config.EnableEarlyData and GnuTLSHasEarlyData and (Int64(lEarlyUntil)>UnixNow);
  Setup(Result);
  if gnutls_session_set_data(FSession,PByte(lData),Length(lData))<0 then
    Exit(False);
  if Result then
    aPeerParams:=lParams;
end;


function TQuicGnuTLSTLS.EarlyDataAccepted: Boolean;

begin
  Result:=(FSession<>nil) and ((gnutls_session_get_flags(FSession) and GNUTLS_SFLAGS_EARLY_DATA)<>0);
end;


{ TQuicGnuTLSBackend }

destructor TQuicGnuTLSBackend.Destroy;

begin
  FFactory.Free;
  inherited Destroy;
end;


function TQuicGnuTLSBackend.Name: String;

begin
  Result:='GnuTLS';
end;


function TQuicGnuTLSBackend.Load: Boolean;

begin
  Result:=GLoaded or QuicInitGnuTLS;
end;


function TQuicGnuTLSBackend.CipherFactory: IQuicCipherFactory;

begin
  if FFactory=nil then
    FFactory:=TQuicGnuTLSCipherFactory.Create;
  Result:=FFactory;
end;


function TQuicGnuTLSBackend.DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext;

begin
  Result:=TQuicGnuTLSContext.Create(aIsServer,aConfig);
end;


initialization
  QuicRegisterTLSBackend(TQuicGnuTLSBackend.Create);
end.
