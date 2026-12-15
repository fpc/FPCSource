{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    QUIC TLS backend on the TLS 1.3 engine of fcl-tls, with packet protection ciphers from fcl-hash.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpQuic.Native;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, FpTls.Types, FpTls.Connection, FpTls.Server, FpTls.Client, FpTls.Credentials, FpTls.X509Verify,
  FpQuic.Consts, FpQuic.Crypto, FpQuic.TLS;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, FpTls.Types, FpTls.Connection, FpTls.Server, FpTls.Client, FpTls.Credentials, FpTls.X509Verify,
  FpQuic.Consts, FpQuic.Crypto, FpQuic.TLS;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Packet protection ciphers on the AES-GCM, ChaCha20-Poly1305 and AES code of fcl-hash.
  TQuicNativeCipherFactory = class(TObject, IQuicCipherFactory)
  public
    // Creates the AEAD of aSuite with a copy of key aKey.
    function CreateAead(aSuite: TQuicCipherSuite; const aKey: TBytes): TQuicAead;
    // Creates the header protection cipher of aSuite with a copy of key aKey.
    function CreateHeaderProtection(aSuite: TQuicCipherSuite; const aKey: TBytes): TQuicHeaderProtection;
  end;

  // fcl-tls configuration, server credentials and client certificate verifier of one endpoint role.
  TQuicNativeContext = class(TQuicTLSContext)
  private
    FServerConfig: TTLSServerConfig;
    FClientConfig: TTLSClientConfig;
    FCredentials: TTLSKeyCredentials;
    FVerifier: TTLSX509Verifier;
    procedure LoadCredentials;
    procedure CreateVerifier;
  public
    // Builds the fcl-tls configuration; raises EQuicTLS when the certificate, key, CA certificates, cipher suites
    // or application protocols cannot be used.
    constructor Create(aIsServer: Boolean; const aConfig: TQuicTLSConfig); override;
    // Frees the configuration, the credentials and the verifier.
    destructor Destroy; override;
    // Creates the TLS session of one connection.
    function CreateSession: TQuicTLSSession; override;
    // fcl-tls settings of a server context, nil for a client; changes apply to sessions created afterwards.
    property ServerConfig: TTLSServerConfig read FServerConfig;
    // fcl-tls settings of a client context, nil for a server; changes apply to sessions created afterwards.
    property ClientConfig: TTLSClientConfig read FClientConfig;
  end;

  // TLS session of one connection: an fcl-tls connection in QUIC mode. Session tickets, resumption and 0-RTT
  // are not supported.
  TQuicNativeTLS = class(TQuicTLSSession)
  private
    FContext: TQuicNativeContext;
    FConnection: TTLSConnection;
    FEvents: IQuicTLSEvents;
    FKeyLog: array of AnsiString;
    FParamsReported: Boolean;
    FAlertReported: Boolean;
    procedure DoKeyLog(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);
    procedure WriteKeyLog;
    procedure Deliver;
  public
    // Session using the settings of aContext, which outlives the session.
    constructor Create(aContext: TQuicNativeContext);
    // Frees the connection, which wipes its secrets.
    destructor Destroy; override;
    // Starts the handshake with the local transport parameters; a client produces its ClientHello here.
    procedure Start(const aEvents: IQuicTLSEvents; const aTransportParams: TBytes); override;
    // Passes in-order CRYPTO data received at aLevel.
    procedure ProvideData(aLevel: TQuicEncryptionLevel; const aData: TBytes); override;
    // True once the handshake is complete.
    function IsComplete: Boolean; override;
    // Application protocol negotiated with ALPN, empty when none.
    function NegotiatedAlpn: AnsiString; override;
    // Returns False: sessions are not resumed.
    function Resume(const aTicket: TBytes; out aPeerParams: TBytes): Boolean; override;
    // Returns False: 0-RTT data is not supported.
    function EarlyDataAccepted: Boolean; override;
    // The fcl-tls connection of the session.
    property Connection: TTLSConnection read FConnection;
  end;

  // Backend on the TLS engine of fcl-tls; it needs no external library.
  TQuicNativeBackend = class(TQuicTLSBackend)
  private
    FFactory: TQuicNativeCipherFactory;
  protected
    // Creates a TQuicNativeContext.
    function DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext; override;
  public
    // Frees the cipher factory.
    destructor Destroy; override;
    // Returns Native.
    function Name: String; override;
    // Returns True.
    function Load: Boolean; override;
    // Cipher factory of the backend.
    function CipherFactory: IQuicCipherFactory; override;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Hash.Aes, System.Hash.ChaCha20Poly1305, FpTls.RecordLayer, FpQuic.Buffers;
{$ELSE FPC_DOTTEDUNITS}
uses
  fpaes, fpchacha20poly1305, FpTls.RecordLayer, FpQuic.Buffers;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrCertificate = 'Cannot load the certificate: %s';
  SErrPrivateKey = 'Cannot load the private key: %s';
  SErrCredentials = 'Unusable certificate or private key: %s';
  SErrCAFile = 'Cannot load the CA certificates';
  SErrCipherSuites = 'Invalid cipher suites';
  SErrAlpn = 'Invalid application protocol name';
  SErrKeyLength = 'Key of %d bytes for cipher suite %d';

const
  TLSSuites: array[TQuicCipherSuite] of TTLSCipherSuite = (tcsAES128GCMSHA256, tcsAES256GCMSHA384,
    tcsChaCha20Poly1305SHA256);
  QuicSuites: array[TTLSCipherSuite] of TQuicCipherSuite = (qcsAes128Gcm, qcsAes256Gcm, qcsChaCha20Poly1305);
  SuiteNames: array[TTLSCipherSuite] of AnsiString = ('TLS_AES_128_GCM_SHA256', 'TLS_AES_256_GCM_SHA384',
    'TLS_CHACHA20_POLY1305_SHA256');
  TLSLevels: array[TQuicEncryptionLevel] of TTLSQuicLevel = (tqlInitial, tqlHandshake, tqlApplication);
  QuicLevels: array[TTLSQuicLevel] of TQuicEncryptionLevel = (qelInitial, qelHandshake, qelApplication);

type
  // AEAD of one packet protection key.
  TNativeAead = class(TQuicAead)
  private
    FAead: TTLSAead;
  public
    // AEAD of aSuite with key aKey; EQuicTLS when the key length does not fit the suite.
    constructor Create(aSuite: TQuicCipherSuite; const aKey: TBytes);
    // Wipes the key.
    destructor Destroy; override;
    // Encrypts aDataLen bytes of aData into aOut, followed by the 16-byte tag.
    procedure Seal(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
      aOut: PByte); override;
    // Decrypts aDataLen bytes (ciphertext and tag) into aOut; False when authentication fails.
    function Open(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
      aOut: PByte): Boolean; override;
  end;

  // AES header protection (RFC 9001 section 5.4.3).
  TNativeAesHP = class(TQuicHeaderProtection)
  private
    FAES: TAES;
  public
    // AES-128 or AES-256 with key aKey.
    constructor Create(const aKey: TBytes);
    // Wipes the key.
    destructor Destroy; override;
    // First 5 bytes of the AES encryption of the 16-byte sample.
    procedure Mask(aSample: PByte; out aMask: TQuicHPMask); override;
  end;

  // ChaCha20 header protection (RFC 9001 section 5.4.4).
  TNativeChaChaHP = class(TQuicHeaderProtection)
  private
    FKey: TChaCha20Key;
  public
    // ChaCha20 with the 32-byte key aKey.
    constructor Create(const aKey: TBytes);
    // Wipes the key.
    destructor Destroy; override;
    // First 5 bytes of the ChaCha20 block with counter sample[0..3] and nonce sample[4..15].
    procedure Mask(aSample: PByte; out aMask: TQuicHPMask); override;
  end;


// Raises EQuicTLS unless aKey has the key length of aSuite.
procedure CheckKeyLength(aSuite: TQuicCipherSuite; const aKey: TBytes);

begin
  if Length(aKey)<>QuicSuiteKeyLength(aSuite) then
    raise EQuicTLS.CreateFmt(SErrKeyLength,[Length(aKey),Ord(aSuite)]);
end;


// Cipher suites of the colon-separated IANA names aNames; nil when aNames is empty.
function ParseCipherSuites(const aNames: AnsiString): TTLSCipherSuites;

var
  lRest, lName: AnsiString;
  lPos, lCount: Integer;
  lSuite: TTLSCipherSuite;
  lFound: Boolean;

begin
  Result:=nil;
  lRest:=Trim(aNames);
  while lRest<>'' do
    begin
    lPos:=Pos(':',lRest);
    if lPos=0 then
      lPos:=Length(lRest)+1;
    lName:=Trim(Copy(lRest,1,lPos-1));
    Delete(lRest,1,lPos);
    lFound:=False;
    for lSuite:=Low(TTLSCipherSuite) to High(TTLSCipherSuite) do
      if SuiteNames[lSuite]=lName then
        begin
        lCount:=Length(Result);
        SetLength(Result,lCount+1);
        Result[lCount]:=lSuite;
        lFound:=True;
        end;
    if not lFound then
      raise EQuicTLS.Create(SErrCipherSuites);
    end;
end;


// Application protocols of aAlpn; raises EQuicTLS for an empty name or one longer than 255 bytes.
function AlpnList(const aAlpn: array of AnsiString): TStringArray;

var
  I: Integer;

begin
  Result:=nil;
  SetLength(Result,Length(aAlpn));
  for I:=0 to High(aAlpn) do
    begin
    if (Length(aAlpn[I])=0) or (Length(aAlpn[I])>255) then
      raise EQuicTLS.Create(SErrAlpn);
    Result[I]:=aAlpn[I];
    end;
end;


{ TNativeAead }

constructor TNativeAead.Create(aSuite: TQuicCipherSuite; const aKey: TBytes);

begin
  inherited Create;
  CheckKeyLength(aSuite,aKey);
  FAead.Init(TLSSuites[aSuite],aKey);
end;


destructor TNativeAead.Destroy;

begin
  FAead.Clear;
  inherited Destroy;
end;


procedure TNativeAead.Seal(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
  aOut: PByte);

var
  lNonce: TTLSNonce;

begin
  Move(aNonce[0],lNonce[0],SizeOf(lNonce));
  FAead.Seal(lNonce,aAD,aADLen,aData,aDataLen,aOut);
end;


function TNativeAead.Open(const aNonce: TQuicNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
  aOut: PByte): Boolean;

var
  lNonce: TTLSNonce;

begin
  Move(aNonce[0],lNonce[0],SizeOf(lNonce));
  Result:=FAead.Open(lNonce,aAD,aADLen,aData,aDataLen,aOut);
end;


{ TNativeAesHP }

constructor TNativeAesHP.Create(const aKey: TBytes);

begin
  inherited Create;
  FAES.Init(aKey);
end;


destructor TNativeAesHP.Destroy;

begin
  FAES.Clear;
  inherited Destroy;
end;


procedure TNativeAesHP.Mask(aSample: PByte; out aMask: TQuicHPMask);

var
  lIn, lOut: TAESBlock;

begin
  Move(aSample^,lIn[0],SizeOf(lIn));
  FAES.EncryptBlock(lIn,lOut);
  Move(lOut[0],aMask[0],SizeOf(aMask));
end;


{ TNativeChaChaHP }

constructor TNativeChaChaHP.Create(const aKey: TBytes);

begin
  inherited Create;
  Move(aKey[0],FKey[0],SizeOf(FKey));
end;


destructor TNativeChaChaHP.Destroy;

begin
  FillChar(FKey,SizeOf(FKey),0);
  inherited Destroy;
end;


procedure TNativeChaChaHP.Mask(aSample: PByte; out aMask: TQuicHPMask);

var
  lCounter: DWord;
  lNonce: TChaCha20Nonce;
  lBlock: TChaCha20Block;

begin
  lCounter:=DWord(aSample[0]) or (DWord(aSample[1]) shl 8) or (DWord(aSample[2]) shl 16) or (DWord(aSample[3]) shl 24);
  Move(aSample[4],lNonce[0],SizeOf(lNonce));
  TChaCha20.Block(FKey,lCounter,lNonce,lBlock);
  Move(lBlock[0],aMask[0],SizeOf(aMask));
  FillChar(lBlock,SizeOf(lBlock),0);
end;


{ TQuicNativeCipherFactory }

function TQuicNativeCipherFactory.CreateAead(aSuite: TQuicCipherSuite; const aKey: TBytes): TQuicAead;

begin
  Result:=TNativeAead.Create(aSuite,aKey);
end;


function TQuicNativeCipherFactory.CreateHeaderProtection(aSuite: TQuicCipherSuite;
  const aKey: TBytes): TQuicHeaderProtection;

begin
  CheckKeyLength(aSuite,aKey);
  if aSuite=qcsChaCha20Poly1305 then
    Result:=TNativeChaChaHP.Create(aKey)
  else
    Result:=TNativeAesHP.Create(aKey);
end;


{ TQuicNativeContext }

constructor TQuicNativeContext.Create(aIsServer: Boolean; const aConfig: TQuicTLSConfig);

var
  lSuites: TTLSCipherSuites;

begin
  inherited Create(aIsServer,aConfig);
  lSuites:=ParseCipherSuites(aConfig.CipherSuites);
  if aIsServer then
    begin
    FServerConfig:=TTLSServerConfig.Create;
    if Length(lSuites)>0 then
      FServerConfig.CipherSuites:=lSuites;
    FServerConfig.ALPNProtocols:=AlpnList(aConfig.Alpn);
    LoadCredentials;
    FServerConfig.Credentials:=FCredentials;
    end
  else
    begin
    FClientConfig:=TTLSClientConfig.Create;
    if Length(lSuites)>0 then
      FClientConfig.CipherSuites:=lSuites;
    FClientConfig.ALPNProtocols:=AlpnList(aConfig.Alpn);
    FClientConfig.VerifyPeer:=aConfig.VerifyPeer;
    if aConfig.VerifyPeer then
      begin
      CreateVerifier;
      FClientConfig.Verifier:=FVerifier;
      end;
    end;
end;


destructor TQuicNativeContext.Destroy;

begin
  FreeAndNil(FServerConfig);
  FreeAndNil(FClientConfig);
  FreeAndNil(FCredentials);
  FreeAndNil(FVerifier);
  inherited Destroy;
end;


procedure TQuicNativeContext.LoadCredentials;

begin
  FCredentials:=TTLSKeyCredentials.Create;
  try
    if Length(Config.CertificateData)>0 then
      FCredentials.LoadCertificates(Config.CertificateData)
    else
      FCredentials.LoadCertificatesFromFile(Config.CertificateFile);
  except
    on E: Exception do
      raise EQuicTLS.CreateFmt(SErrCertificate,[E.Message]);
  end;
  try
    if Length(Config.PrivateKeyData)>0 then
      FCredentials.LoadPrivateKey(Config.PrivateKeyData)
    else
      FCredentials.LoadPrivateKeyFromFile(Config.PrivateKeyFile);
  except
    on E: Exception do
      raise EQuicTLS.CreateFmt(SErrPrivateKey,[E.Message]);
  end;
  try
    FCredentials.Validate;
  except
    on E: Exception do
      raise EQuicTLS.CreateFmt(SErrCredentials,[E.Message]);
  end;
end;


procedure TQuicNativeContext.CreateVerifier;

var
  lCount: Integer;

begin
  FVerifier:=TTLSX509Verifier.Create;
  if (Config.CAFile='') and (Config.CAPath='') then
    begin
    FVerifier.TrustStore:=TLSSystemTrustStore;
    Exit;
    end;
  lCount:=0;
  try
    if Config.CAFile<>'' then
      lCount:=FVerifier.TrustStore.AddCertificatesFromFile(Config.CAFile);
    if Config.CAPath<>'' then
      Inc(lCount,FVerifier.TrustStore.AddCertificatesFromDirectory(Config.CAPath));
  except
    on E: Exception do
      raise EQuicTLS.Create(SErrCAFile);
  end;
  if lCount=0 then
    raise EQuicTLS.Create(SErrCAFile);
end;


function TQuicNativeContext.CreateSession: TQuicTLSSession;

begin
  Result:=TQuicNativeTLS.Create(Self);
end;


{ TQuicNativeTLS }

constructor TQuicNativeTLS.Create(aContext: TQuicNativeContext);

begin
  inherited Create;
  FContext:=aContext;
  if aContext.IsServer then
    FConnection:=TTLSServerConnection.Create(aContext.FServerConfig)
  else
    FConnection:=TTLSClientConnection.Create(aContext.FClientConfig,aContext.Config.ServerName);
  if aContext.Config.KeyLogFile<>'' then
    FConnection.OnKeyLog:=@DoKeyLog;
end;


destructor TQuicNativeTLS.Destroy;

begin
  FreeAndNil(FConnection);
  inherited Destroy;
end;


procedure TQuicNativeTLS.DoKeyLog(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);

var
  lCount: Integer;

begin
  lCount:=Length(FKeyLog);
  SetLength(FKeyLog,lCount+1);
  FKeyLog[lCount]:=aLabel+' '+QuicBytesToHex(aClientRandom)+' '+QuicBytesToHex(aSecret);
end;


// Appends the key log lines collected during the last call into the engine to the key log file.
procedure TQuicNativeTLS.WriteKeyLog;

var
  lLines: array of AnsiString;
  lLine: AnsiString;

begin
  lLines:=FKeyLog;
  FKeyLog:=nil;
  for lLine in lLines do
    QuicAppendKeyLog(FContext.Config.KeyLogFile,lLine);
end;


// Passes the output of the engine to the events: key log lines, handshake data, secrets, peer transport
// parameters and the alert of a failed handshake.
procedure TQuicNativeTLS.Deliver;

var
  lItem: TTLSQuicItem;

begin
  WriteKeyLog;
  while FConnection.TakeQuicItem(lItem) do
    try
      if lItem.Kind=tqiData then
        FEvents.TLSSendCrypto(QuicLevels[lItem.Level],lItem.Data)
      else
        FEvents.TLSSecret(QuicLevels[lItem.Level],lItem.Kind=tqiWriteSecret,QuicSuites[FConnection.CipherSuite],
          Copy(lItem.Data));
    finally
      if lItem.Kind<>tqiData then
        TLSWipe(lItem.Data);
    end;
  if FConnection.HasPeerTransportParameters and not FParamsReported then
    begin
    FParamsReported:=True;
    FEvents.TLSPeerTransportParams(FConnection.PeerTransportParameters);
    end;
  if (FConnection.State=tcsFailed) and (FConnection.AlertSent>=0) and not FAlertReported then
    begin
    FAlertReported:=True;
    FEvents.TLSAlert(FConnection.AlertSent);
    end;
end;


procedure TQuicNativeTLS.Start(const aEvents: IQuicTLSEvents; const aTransportParams: TBytes);

begin
  FEvents:=aEvents;
  FConnection.EnableQuic(aTransportParams);
  if not FContext.IsServer then
    try
      TTLSClientConnection(FConnection).Start;
    except
      on E: ETLSError do
        raise EQuicTLS.Create(E.Message);
    end;
  Deliver;
end;


procedure TQuicNativeTLS.ProvideData(aLevel: TQuicEncryptionLevel; const aData: TBytes);

begin
  FConnection.FeedHandshake(TLSLevels[aLevel],aData);
  Deliver;
end;


function TQuicNativeTLS.IsComplete: Boolean;

begin
  Result:=FConnection.State=tcsConnected;
end;


function TQuicNativeTLS.NegotiatedAlpn: AnsiString;

begin
  Result:=FConnection.ALPNProtocol;
end;


function TQuicNativeTLS.Resume(const aTicket: TBytes; out aPeerParams: TBytes): Boolean;

begin
  aPeerParams:=nil;
  Result:=False;
end;


function TQuicNativeTLS.EarlyDataAccepted: Boolean;

begin
  Result:=False;
end;


{ TQuicNativeBackend }

destructor TQuicNativeBackend.Destroy;

begin
  FFactory.Free;
  inherited Destroy;
end;


function TQuicNativeBackend.Name: String;

begin
  Result:='Native';
end;


function TQuicNativeBackend.Load: Boolean;

begin
  Result:=True;
end;


function TQuicNativeBackend.CipherFactory: IQuicCipherFactory;

begin
  if FFactory=nil then
    FFactory:=TQuicNativeCipherFactory.Create;
  Result:=FFactory;
end;


function TQuicNativeBackend.DoCreateContext(aIsServer: Boolean; const aConfig: TQuicTLSConfig): TQuicTLSContext;

begin
  Result:=TQuicNativeContext.Create(aIsServer,aConfig);
end;


initialization
  QuicRegisterTLSBackend(TQuicNativeBackend.Create);
end.
