{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Minimal TLS 1.3 client and test credentials for driving TTLSServerConnection in tests.
}
unit utlstestclient;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fphashutils, fptlskdf, fpx25519, fpecc, fpecc384, fpecdsa, fprsa, fpmlkem, FpTls.Consts, FpTls.Types,
  FpTls.Buffers, FpTls.RecordLayer, FpTls.Server;

type
  // ECDSA P-256 credentials with an arbitrary certificate chain.
  TTestECDSACredentials = class(TTLSServerCredentials)
  private
    FPrivateKey: TEccPrivateKey;
    FChain: TTLSCertificateChain;
  public
    // Credentials with a new random key and chain aChain.
    constructor Create(const aChain: TTLSCertificateChain);
    // The chain passed to Create.
    function CertificateChain: TTLSCertificateChain; override;
    // ecdsa_secp256r1_sha256.
    function SignatureSchemes: TTLSSignatureSchemes; override;
    // DER ECDSA signature of the SHA-256 hash of aData.
    function Sign(aScheme: Word; const aData: TBytes): TBytes; override;
    // Public key of the private key.
    function PublicKey: TEccPublicKey;
  end;

  // RSA-PSS credentials from the key components of RFC 8448.
  TTestRSACredentials = class(TTLSServerCredentials)
  private
    FRSA: TRSA;
    FChain: TTLSCertificateChain;
  public
    // Credentials with the RFC 8448 key and chain aChain.
    constructor Create(const aChain: TTLSCertificateChain);
    // Release the key.
    destructor Destroy; override;
    // The chain passed to Create.
    function CertificateChain: TTLSCertificateChain; override;
    // rsa_pss_rsae_sha256.
    function SignatureSchemes: TTLSSignatureSchemes; override;
    // RSA-PSS signature of aData with a SHA-256 hash and salt.
    function Sign(aScheme: Word; const aData: TBytes): TBytes; override;
  end;

  // Replacement for an outgoing handshake message.
  TTestMessageFilter = function(const aMessage: TBytes): TBytes of object;

  // Client side of a TLS 1.3 handshake without certificate validation.
  TTestTLSClient = class
  private
    FInput: TTLSByteQueue;
    FOutput: TTLSByteQueue;
    FAppData: TTLSByteQueue;
    FHandshake: TTLSHandshakeAssembler;
    FRead: TTLSRecordCipher;
    FWrite: TTLSRecordCipher;
    FTranscript: TTLSTranscriptHash;
    FSuite: TTLSCipherSuite;
    FHash: TTLSHashAlgorithm;
    FClientHello: TBytes;
    FRandom: TBytes;
    FX25519Private: TX25519Key;
    FEccPrivate: TEccPrivateKey;
    FEccPublic: TEccPublicKey;
    FEcc384Private: TEcc384PrivateKey;
    FHybridX25519Private: TX25519Key;
    FMLKemDecapsKey: TBytes;
    FClientHandshakeSecret: TBytes;
    FServerHandshakeSecret: TBytes;
    FHandshakeSecret: TBytes;
    FHelloRetry: Boolean;
    FConnected: Boolean;
    FServerFinishedOK: Boolean;
    FSelectedGroup: Word;
    FServerAlert: Integer;
    FServerALPN: String;
    FServerNameAck: Boolean;
    FCertificates: TTLSCertificateChain;
    FVerifyScheme: Word;
    FVerifySignature: TBytes;
    FVerifyContent: TBytes;
    FKeyUpdatesReceived: Integer;
    FCCSSent: Boolean;
    procedure SendCompatibilityCCS;
    function BuildClientHello(const aShareGroups: TTLSWordArray): TBytes;
    procedure ProcessMessage(const aMessage: TBytes);
    procedure ProcessServerHello(const aMessage: TBytes);
    procedure ProcessFinished(const aMessage: TBytes);
    procedure SendHandshake(const aMessage: TBytes);
    function KeyShare(aGroup: Word): TBytes;
  public
    // Offered cipher suite code points.
    CipherSuites: TTLSWordArray;
    // Offered groups.
    Groups: TTLSWordArray;
    // Groups with a key share in the first ClientHello.
    KeyShareGroups: TTLSWordArray;
    // Offered signature schemes.
    SignatureSchemes: TTLSWordArray;
    // Host name sent in server_name, none when empty.
    ServerName: String;
    // Offered application protocols.
    ALPNProtocols: TStringArray;
    // legacy_session_id; non-empty selects middlebox compatibility mode.
    SessionID: TBytes;
    // Send the early_data extension.
    EarlyData: Boolean;
    // Extensions left out of the ClientHello.
    SkipExtensions: TTLSWordArray;
    // Raw bytes appended to the ClientHello extensions.
    ExtraExtensions: TBytes;
    // Value sent instead of the first key share.
    KeyShareOverride: TBytes;
    // Returns the handshake bytes sent instead of the client Finished message passed to it.
    FinishedFilter: TTestMessageFilter;
    // Client offering all suites, both groups and an x25519 key share.
    constructor Create;
    // Release the client.
    destructor Destroy; override;
    // Queue the first ClientHello.
    procedure Start;
    // Process bytes from the server.
    procedure Feed(const aData: TBytes);
    // Remove and return all bytes for the server.
    function TakeOutput: TBytes;
    // Queue application data.
    procedure SendAppData(const aData: TBytes);
    // Queue a KeyUpdate and switch to the next write key.
    procedure SendKeyUpdate(aRequest: Byte);
    // Queue an alert, protected when keys are set.
    procedure SendAlert(aLevel, aDescription: Byte);
    // Queue a protected record with arbitrary content.
    procedure SendProtected(aType: Byte; const aContent: TBytes);
    // Received application data.
    function TakeAppData: TBytes;
    // ClientHello as sent.
    property ClientHello: TBytes read FClientHello;
    // True when the server sent a HelloRetryRequest.
    property HelloRetry: Boolean read FHelloRetry;
    // True once the server Finished verified and the client Finished is queued.
    property Connected: Boolean read FConnected;
    // True when the server Finished verified.
    property ServerFinishedOK: Boolean read FServerFinishedOK;
    // Group of the ServerHello key share.
    property SelectedGroup: Word read FSelectedGroup;
    // Cipher suite of the ServerHello.
    property Suite: TTLSCipherSuite read FSuite;
    // Last alert description received, -1 when none.
    property ServerAlert: Integer read FServerAlert;
    // Application protocol in EncryptedExtensions.
    property ServerALPN: String read FServerALPN;
    // True when EncryptedExtensions acknowledged server_name.
    property ServerNameAck: Boolean read FServerNameAck;
    // Certificates of the Certificate message.
    property Certificates: TTLSCertificateChain read FCertificates;
    // Scheme of CertificateVerify.
    property VerifyScheme: Word read FVerifyScheme;
    // Signature of CertificateVerify.
    property VerifySignature: TBytes read FVerifySignature;
    // Signed content of CertificateVerify.
    property VerifyContent: TBytes read FVerifyContent;
    // Number of KeyUpdate messages received.
    property KeyUpdatesReceived: Integer read FKeyUpdatesReceived;
    // Record protection for writing.
    property WriteCipher: TTLSRecordCipher read FWrite;
  end;

// Pass output between aClient and aServer until both are idle.
procedure TLSExchange(aClient: TTestTLSClient; aServer: TTLSServerConnection);
// True when aSignature is a valid ecdsa_secp256r1_sha256 signature of aContent for aPublicKey.
function VerifyECDSA(const aPublicKey: TEccPublicKey; const aContent, aSignature: TBytes): Boolean;
// True when aSignature is a valid rsa_pss_rsae_sha256 signature of aContent for the RFC 8448 key.
function VerifyRSAPSS(const aContent, aSignature: TBytes): Boolean;

const
  RFCModulus =
    'b4bb498f8279303d980836399b36c6988c0c68de55e1bdb826d3901a2461eafd2de49a91d015abbc9a95137ace6c1af1'+
    '9eaa6af98c7ced43120998e187a80ee0ccb0524b1b018c3e0b63264d449a6d38e22a5fda430846748030530ef0461c8c'+
    'a9d9efbfae8ea6d1d03e2bd193eff0ab9a8002c47428a6d35a8d88d79f7f1e3f';
  RFCPublicExponent =
    '010001';
  RFCPrivateExponent =
    '04dea705d43a6ea7209dd8072111a83c81e322a59278b33480641eaf7c0a6985b8e31c44f6de62e1b4c2309f6126e77b'+
    '7c41e923314bbfa3881305dc1217f16c819ce538e922f369828d0e57195d8c8488460207b2faa726bcf708bbd7db7f67'+
    '9f893492fc2a622e08970aac441ce4e0c3088df25ae679233df8a3bda2ff9941';
  RFCPrime1 =
    'e435fb7cc83737756dacea96ab7f59a2cc1069db7deb190e17e33a532b273f30a327aa0aaabc58cd67466af9845fadc6'+
    '75fe094af92c4bd1f2c1bc33dd2e0515';
  RFCPrime2 =
    'cabd3bc0e0438664c8d4cc9f99977a94d9bbfead8e43870abae3f7eb8b4e0eee8af1d9b4719ba6196cf2cbbaeeebf8b3'+
    '490afe9e9ffa74a88aa51fc645629303';
  RFCExponent1 =
    '3f57345c27fe1b687e6e761627b78b1b826433dd760fa0bea6a6acf39490aa1b47cda4869d68f584dd5b5029bd32093b'+
    '8258661fe715025e5d70a45a08d3d319';
  RFCExponent2 =
    '183da01363bd2f2885cacbdc9964bf4764f1517636f86401286f71893c52ccfe40a6c23d0d086b47c6fb10d8fd1041e0'+
    '4def7e9a40ce957c417794e10412d139';
  RFCCoefficient =
    '839ca9a085e4286b2c90e466997a2c681f21339aa3477814e4dec11833050ed50dd13cc038048a43c59b2acc416889c0'+
    '37665fe5afa605969f8c01dfa5ca969d';

implementation

const
  HelloRetryRandomHex = 'cf21ad74e59a6111be1d8c021e65b891c2a211167abb8c5e079e09e2c8a8339c';


// Bytes of the single-byte string aText.
function BytesOf(const aText: AnsiString): TBytes;

begin
  Result:=nil;
  SetLength(Result,Length(aText));
  if Length(aText)>0 then
    Move(aText[1],Result[0],Length(aText));
end;


// Handshake message with type aType and body aBody.
function HandshakeMessage(aType: Byte; const aBody: TBytes): TBytes;

var
  W: TTLSWriter;
  lPos: SizeInt;

begin
  W.Init;
  W.AddU8(aType);
  lPos:=W.BeginVector(3);
  W.AddBytes(aBody);
  W.EndVector(lPos,3);
  Result:=W.Data;
end;


procedure TLSExchange(aClient: TTestTLSClient; aServer: TTLSServerConnection);

var
  lToServer, lToClient: TBytes;

begin
  repeat
    lToServer:=aClient.TakeOutput;
    if Length(lToServer)>0 then
      aServer.Feed(lToServer);
    lToClient:=aServer.TakeOutput;
    if Length(lToClient)>0 then
      aClient.Feed(lToClient);
  until (Length(lToServer)=0) and (Length(lToClient)=0);
end;


function VerifyECDSA(const aPublicKey: TEccPublicKey; const aContent, aSignature: TBytes): Boolean;

var
  lHash: TBytes;
  lEccHash: TEccHash;
  lSignature: TEccSignature;

begin
  Result:=TECDSA.SignatureFromDER(aSignature,lSignature);
  if not Result then
    Exit;
  lHash:=TTLS.Hash(thaSHA256,aContent);
  Move(lHash[0],lEccHash[0],SizeOf(lEccHash));
  Result:=EcdsaVerify(aPublicKey,lEccHash,lSignature);
end;


function VerifyRSAPSS(const aContent, aSignature: TBytes): Boolean;

var
  lRSA: TRSA;
  lKey: TX509RSAPublicKey;
  lHashInfo: TRSAHashFuncInfo;

begin
  lKey.InitWithHexStrings(RFCModulus,RFCPublicExponent);
  RSACreate(lRSA);
  try
    RSAInitFromPublicKey(lRSA,lKey);
    if Length(aSignature)<>lRSA.ModulusLen then
      Exit(False);
    lHashInfo.UseSHA256;
    Result:=RSASSA_PSS_Verify(lRSA,PByte(aContent),Length(aContent),@lHashInfo,PByte(aSignature),
      RSA_PSS_SaltLen_HashLen)=0;
  finally
    RSAFree(lRSA);
  end;
end;


{ TTestECDSACredentials }

constructor TTestECDSACredentials.Create(const aChain: TTLSCertificateChain);

var
  lPublic: TEccPublicKey;

begin
  inherited Create;
  FChain:=aChain;
  if not EccMakeKey(lPublic,FPrivateKey) then
    raise Exception.Create('Test key generation failed');
end;


function TTestECDSACredentials.CertificateChain: TTLSCertificateChain;

begin
  Result:=FChain;
end;


function TTestECDSACredentials.SignatureSchemes: TTLSSignatureSchemes;

begin
  Result:=[TLSSigEcdsaSecp256r1Sha256];
end;


function TTestECDSACredentials.Sign(aScheme: Word; const aData: TBytes): TBytes;

var
  lHash: TBytes;
  lEccHash: TEccHash;
  lSignature: TEccSignature;

begin
  Result:=nil;
  if aScheme<>TLSSigEcdsaSecp256r1Sha256 then
    Exit;
  lHash:=TTLS.Hash(thaSHA256,aData);
  Move(lHash[0],lEccHash[0],SizeOf(lEccHash));
  if EcdsaSign(FPrivateKey,lEccHash,lSignature) then
    Result:=TECDSA.SignatureToDER(lSignature);
end;


function TTestECDSACredentials.PublicKey: TEccPublicKey;

begin
  EccPublicKeyFromPrivateKey(Result,FPrivateKey);
end;


{ TTestRSACredentials }

constructor TTestRSACredentials.Create(const aChain: TTLSCertificateChain);

var
  lKey: TX509RSAPrivateKey;

begin
  inherited Create;
  FChain:=aChain;
  lKey.InitWithHexStrings(RFCModulus,RFCPublicExponent,RFCPrivateExponent,RFCPrime1,RFCPrime2,RFCExponent1,
    RFCExponent2,RFCCoefficient);
  RSACreate(FRSA);
  RSAInitFromX509PrivateKey(FRSA,lKey);
end;


destructor TTestRSACredentials.Destroy;

begin
  RSAFree(FRSA);
  inherited Destroy;
end;


function TTestRSACredentials.CertificateChain: TTLSCertificateChain;

begin
  Result:=FChain;
end;


function TTestRSACredentials.SignatureSchemes: TTLSSignatureSchemes;

begin
  Result:=[TLSSigRsaPssRsaeSha256];
end;


function TTestRSACredentials.Sign(aScheme: Word; const aData: TBytes): TBytes;

var
  lHashInfo: TRSAHashFuncInfo;

begin
  Result:=nil;
  if aScheme<>TLSSigRsaPssRsaeSha256 then
    Exit;
  lHashInfo.UseSHA256;
  SetLength(Result,FRSA.ModulusLen);
  if RSASSA_PSS_Sign(FRSA,PByte(aData),Length(aData),@lHashInfo,PByte(Result),RSA_PSS_SaltLen_HashLen)<=0 then
    Result:=nil;
end;


{ TTestTLSClient }

constructor TTestTLSClient.Create;

begin
  inherited Create;
  FInput:=TTLSByteQueue.Create;
  FOutput:=TTLSByteQueue.Create;
  FAppData:=TTLSByteQueue.Create;
  FHandshake:=TTLSHandshakeAssembler.Create;
  FRead:=TTLSRecordCipher.Create;
  FWrite:=TTLSRecordCipher.Create;
  FServerAlert:=-1;
  CipherSuites:=[TLS_AES_128_GCM_SHA256,TLS_CHACHA20_POLY1305_SHA256,TLS_AES_256_GCM_SHA384];
  Groups:=[TLSGroupX25519,TLSGroupSecp256r1];
  KeyShareGroups:=[TLSGroupX25519];
  SignatureSchemes:=[TLSSigEcdsaSecp256r1Sha256,TLSSigRsaPssRsaeSha256];
end;


destructor TTestTLSClient.Destroy;

begin
  FRead.Free;
  FWrite.Free;
  FHandshake.Free;
  FAppData.Free;
  FOutput.Free;
  FInput.Free;
  inherited Destroy;
end;


function TTestTLSClient.KeyShare(aGroup: Word): TBytes;

var
  lPublic: TX25519Key;
  lEcc384Public: TEcc384PublicKey;
  lEncapsKey: TBytes;

begin
  if aGroup=TLSGroupX25519 then
    begin
    SecureRandomBytes(@FX25519Private[0],X25519KeySize);
    TX25519.PublicKey(FX25519Private,lPublic);
    Result:=TX25519.KeyToBytes(lPublic);
    end
  else if aGroup=TLSGroupSecp256r1 then
    begin
    if not EccMakeKey(FEccPublic,FEccPrivate) then
      raise Exception.Create('Test key generation failed');
    SetLength(Result,65);
    EccExportX963(FEccPublic,PByteBuffer(PByte(Result)),65);
    end
  else if aGroup=TLSGroupSecp384r1 then
    begin
    if not Ecc384MakeKey(lEcc384Public,FEcc384Private) then
      raise Exception.Create('Test key generation failed');
    SetLength(Result,97);
    Ecc384ExportX963(lEcc384Public,PByte(Result),97);
    end
  else if aGroup=TLSGroupX25519MLKEM768 then
    begin
    TMLKem768.GenerateKeyPair(lEncapsKey,FMLKemDecapsKey);
    SecureRandomBytes(@FHybridX25519Private[0],X25519KeySize);
    TX25519.PublicKey(FHybridX25519Private,lPublic);
    Result:=Concat(lEncapsKey,TX25519.KeyToBytes(lPublic));
    end
  else
    begin
    SetLength(Result,32);
    FillChar(Result[0],32,7);
    end;
end;


function TTestTLSClient.BuildClientHello(const aShareGroups: TTLSWordArray): TBytes;

var
  W: TTLSWriter;
  lShare: TBytes;
  lExts, lExt, lList, lItem: SizeInt;
  I: Integer;

  function Use(aType: Word): Boolean;

  var
    J: Integer;

  begin
    Result:=True;
    for J:=0 to Length(SkipExtensions)-1 do
      if SkipExtensions[J]=aType then
        Exit(False);
  end;

begin
  W.Init;
  W.AddU16(TLSVersion12);
  if Length(FRandom)=0 then
    FRandom:=SecureRandomBytes(32);
  W.AddBytes(FRandom);
  lItem:=W.BeginVector(1);
  W.AddBytes(SessionID);
  W.EndVector(lItem,1);
  lList:=W.BeginVector(2);
  for I:=0 to Length(CipherSuites)-1 do
    W.AddU16(CipherSuites[I]);
  W.EndVector(lList,2);
  W.AddU8(1);
  W.AddU8(0);
  lExts:=W.BeginVector(2);
  if (ServerName<>'') and Use(TLSExtServerName) then
    begin
    W.AddU16(TLSExtServerName);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(2);
    W.AddU8(0);
    lItem:=W.BeginVector(2);
    W.AddBytes(PByte(PAnsiChar(ServerName)),Length(ServerName));
    W.EndVector(lItem,2);
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  if Use(TLSExtSupportedGroups) then
    begin
    W.AddU16(TLSExtSupportedGroups);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(2);
    for I:=0 to Length(Groups)-1 do
      W.AddU16(Groups[I]);
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  if Use(TLSExtKeyShare) then
    begin
    W.AddU16(TLSExtKeyShare);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(2);
    for I:=0 to Length(aShareGroups)-1 do
      begin
      W.AddU16(aShareGroups[I]);
      lItem:=W.BeginVector(2);
      lShare:=KeyShare(aShareGroups[I]);
      if (I=0) and (Length(KeyShareOverride)>0) then
        lShare:=KeyShareOverride;
      W.AddBytes(lShare);
      W.EndVector(lItem,2);
      end;
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  if Use(TLSExtSupportedVersions) then
    begin
    W.AddU16(TLSExtSupportedVersions);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(1);
    W.AddU16(TLSVersion13);
    W.EndVector(lList,1);
    W.EndVector(lExt,2);
    end;
  if Use(TLSExtSignatureAlgorithms) then
    begin
    W.AddU16(TLSExtSignatureAlgorithms);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(2);
    for I:=0 to Length(SignatureSchemes)-1 do
      W.AddU16(SignatureSchemes[I]);
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  W.AddBytes(ExtraExtensions);
  if Length(ALPNProtocols)>0 then
    begin
    W.AddU16(TLSExtALPN);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(2);
    for I:=0 to Length(ALPNProtocols)-1 do
      begin
      lItem:=W.BeginVector(1);
      W.AddBytes(PByte(PAnsiChar(ALPNProtocols[I])),Length(ALPNProtocols[I]));
      W.EndVector(lItem,1);
      end;
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  if EarlyData and not FHelloRetry then
    begin
    W.AddU16(TLSExtEarlyData);
    W.AddU16(0);
    end;
  W.EndVector(lExts,2);
  Result:=HandshakeMessage(TLSHandshakeClientHello,W.Data);
end;


procedure TTestTLSClient.SendHandshake(const aMessage: TBytes);

begin
  if FWrite.Active then
    FWrite.Seal(TLSContentHandshake,PByte(aMessage),Length(aMessage),FOutput)
  else
    TLSWritePlainRecord(TLSContentHandshake,PByte(aMessage),Length(aMessage),FOutput);
end;


procedure TTestTLSClient.Start;

begin
  FClientHello:=BuildClientHello(KeyShareGroups);
  SendHandshake(FClientHello);
end;


procedure TTestTLSClient.Feed(const aData: TBytes);

var
  lHeader: TTLSRecordHeader;
  lBody, lContent, lMessage: TBytes;
  lType: Byte;

begin
  FInput.Append(aData);
  while TLSNextRecord(FInput,lHeader,lBody) do
    begin
    lType:=lHeader[0];
    lContent:=lBody;
    if (lType=TLSContentApplicationData) and FRead.Active then
      if not FRead.Open(lHeader,PByte(lBody),Length(lBody),lType,lContent) then
        raise Exception.Create('Test client: record authentication failed');
    case lType of
      TLSContentChangeCipherSpec:
        ;
      TLSContentAlert:
        FServerAlert:=lContent[1];
      TLSContentHandshake:
        begin
        FHandshake.Append(PByte(lContent),Length(lContent));
        while FHandshake.NextMessage(lMessage) do
          ProcessMessage(lMessage);
        end;
      TLSContentApplicationData:
        FAppData.Append(lContent);
    end;
    end;
end;


procedure TTestTLSClient.ProcessMessage(const aMessage: TBytes);

var
  R, lExts, lData, lList: TTLSReader;
  lType: Word;
  lCount: Integer;

begin
  case aMessage[0] of
    TLSHandshakeServerHello:
      ProcessServerHello(aMessage);
    TLSHandshakeEncryptedExtensions:
      begin
      R.Init(PByte(aMessage)+4,Length(aMessage)-4);
      lExts:=R.ReadVector(2);
      while not lExts.AtEnd do
        begin
        lType:=lExts.ReadU16;
        lData:=lExts.ReadVector(2);
        if lType=TLSExtServerName then
          FServerNameAck:=True
        else if lType=TLSExtALPN then
          begin
          lList:=lData.ReadVector(2);
          lData:=lList.ReadVector(1);
          SetString(FServerALPN,PAnsiChar(lData.Current),lData.Remaining);
          end;
        end;
      FTranscript.Update(aMessage);
      end;
    TLSHandshakeCertificate:
      begin
      R.Init(PByte(aMessage)+4,Length(aMessage)-4);
      R.ReadVector(1);
      lList:=R.ReadVector(3);
      while not lList.AtEnd do
        begin
        lData:=lList.ReadVector(3);
        lCount:=Length(FCertificates);
        SetLength(FCertificates,lCount+1);
        FCertificates[lCount]:=lData.ReadBytes(lData.Remaining);
        lList.ReadVector(2);
        end;
      FTranscript.Update(aMessage);
      end;
    TLSHandshakeCertificateVerify:
      begin
      R.Init(PByte(aMessage)+4,Length(aMessage)-4);
      FVerifyScheme:=R.ReadU16;
      lData:=R.ReadVector(2);
      FVerifySignature:=lData.ReadBytes(lData.Remaining);
      FVerifyContent:=Concat(BytesOf(StringOfChar(' ',64)+'TLS 1.3, server CertificateVerify'),[0],
        FTranscript.Value);
      FTranscript.Update(aMessage);
      end;
    TLSHandshakeFinished:
      ProcessFinished(aMessage);
    TLSHandshakeKeyUpdate:
      begin
      Inc(FKeyUpdatesReceived);
      FRead.UpdateSecret;
      if aMessage[4]=1 then
        SendKeyUpdate(0);
      end;
  end;
end;


procedure TTestTLSClient.ProcessServerHello(const aMessage: TBytes);

var
  R, lExts, lData: TTLSReader;
  lRandom, lHash, lShare, lShared, lZeros, lEarly, lDerived, lHello: TBytes;
  lSuiteCode, lType: Word;
  S: TTLSCipherSuite;
  lPeer, lSecret: TX25519Key;
  lEccPeer: TEccPublicKey;
  lEccSecret: TEccSecretKey;
  lEcc384Peer: TEcc384PublicKey;
  lEcc384Secret: TEcc384SecretKey;
  lMLKemSecret: TMLKemSharedSecret;

begin
  R.Init(PByte(aMessage)+4,Length(aMessage)-4);
  R.ReadU16;
  lRandom:=R.ReadBytes(32);
  R.ReadVector(1);
  lSuiteCode:=R.ReadU16;
  for S in TTLSCipherSuite do
    if TLSCipherSuiteCode(S)=lSuiteCode then
      FSuite:=S;
  FHash:=TLSCipherSuiteHash(FSuite);
  R.ReadU8;
  lExts:=R.ReadVector(2);
  lShare:=nil;
  while not lExts.AtEnd do
    begin
    lType:=lExts.ReadU16;
    lData:=lExts.ReadVector(2);
    if lType=TLSExtKeyShare then
      begin
      FSelectedGroup:=lData.ReadU16;
      if not lData.AtEnd then
        begin
        lData:=lData.ReadVector(2);
        lShare:=lData.ReadBytes(lData.Remaining);
        end;
      end;
    end;
  if LowerCase(BytesToHexStr(lRandom))=HelloRetryRandomHex then
    begin
    FHelloRetry:=True;
    FTranscript.Init(FHash);
    lHash:=TTLS.Hash(FHash,FClientHello);
    FTranscript.Update(Concat([TLSHandshakeMessageHash,0,0,Length(lHash)],lHash));
    FTranscript.Update(aMessage);
    lHello:=BuildClientHello([FSelectedGroup]);
    FTranscript.Update(lHello);
    SendCompatibilityCCS;
    SendHandshake(lHello);
    Exit;
    end;
  if not FHelloRetry then
    begin
    FTranscript.Init(FHash);
    FTranscript.Update(FClientHello);
    end;
  FTranscript.Update(aMessage);
  if FSelectedGroup=TLSGroupX25519 then
    begin
    TX25519.KeyFromBytes(lShare,lPeer);
    TX25519.SharedSecret(FX25519Private,lPeer,lSecret);
    lShared:=TX25519.KeyToBytes(lSecret);
    end
  else if FSelectedGroup=TLSGroupX25519MLKEM768 then
    begin
    TMLKem768.Decapsulate(FMLKemDecapsKey,Copy(lShare,0,MLKem768CiphertextSize),lMLKemSecret);
    TX25519.KeyFromBytes(Copy(lShare,MLKem768CiphertextSize,X25519KeySize),lPeer);
    TX25519.SharedSecret(FHybridX25519Private,lPeer,lSecret);
    SetLength(lShared,MLKemSharedSecretSize);
    Move(lMLKemSecret[0],lShared[0],MLKemSharedSecretSize);
    lShared:=Concat(lShared,TX25519.KeyToBytes(lSecret));
    end
  else if FSelectedGroup=TLSGroupSecp384r1 then
    begin
    Ecc384ImportX963(PByte(lShare),Length(lShare),lEcc384Peer);
    Ecdh384SharedSecret(lEcc384Peer,FEcc384Private,lEcc384Secret);
    SetLength(lShared,SizeOf(lEcc384Secret));
    Move(lEcc384Secret[0],lShared[0],SizeOf(lEcc384Secret));
    end
  else
    begin
    EccImportX963(PByteBuffer(PByte(lShare)),Length(lShare),lEccPeer);
    EcdhSharedSecret(lEccPeer,FEccPrivate,lEccSecret);
    SetLength(lShared,32);
    Move(lEccSecret[0],lShared[0],32);
    end;
  SetLength(lZeros,TTLS.HashLength(FHash));
  lEarly:=TTLS.HkdfExtract(FHash,nil,lZeros);
  lDerived:=TTLS.DeriveSecret(FHash,lEarly,'derived',TTLS.Hash(FHash,nil));
  FHandshakeSecret:=TTLS.HkdfExtract(FHash,lDerived,lShared);
  FClientHandshakeSecret:=TTLS.DeriveSecret(FHash,FHandshakeSecret,'c hs traffic',FTranscript.Value);
  FServerHandshakeSecret:=TTLS.DeriveSecret(FHash,FHandshakeSecret,'s hs traffic',FTranscript.Value);
  FRead.SetSecret(FSuite,FServerHandshakeSecret);
end;


procedure TTestTLSClient.ProcessFinished(const aMessage: TBytes);

var
  lExpected, lHash, lZeros, lDerived, lMaster, lClientApp, lServerApp, lFinished: TBytes;

begin
  lExpected:=TTLS.FinishedVerifyData(FHash,FServerHandshakeSecret,FTranscript.Value);
  FServerFinishedOK:=(Length(aMessage)-4=Length(lExpected))
    and ConstantTimeEqual(@aMessage[4],@lExpected[0],Length(lExpected));
  FTranscript.Update(aMessage);
  lHash:=FTranscript.Value;
  SetLength(lZeros,TTLS.HashLength(FHash));
  lDerived:=TTLS.DeriveSecret(FHash,FHandshakeSecret,'derived',TTLS.Hash(FHash,nil));
  lMaster:=TTLS.HkdfExtract(FHash,lDerived,lZeros);
  lClientApp:=TTLS.DeriveSecret(FHash,lMaster,'c ap traffic',lHash);
  lServerApp:=TTLS.DeriveSecret(FHash,lMaster,'s ap traffic',lHash);
  SendCompatibilityCCS;
  FWrite.SetSecret(FSuite,FClientHandshakeSecret);
  lFinished:=HandshakeMessage(TLSHandshakeFinished,TTLS.FinishedVerifyData(FHash,FClientHandshakeSecret,lHash));
  if Assigned(FinishedFilter) then
    lFinished:=FinishedFilter(lFinished);
  SendHandshake(lFinished);
  FWrite.SetSecret(FSuite,lClientApp);
  FRead.SetSecret(FSuite,lServerApp);
  FConnected:=FServerFinishedOK;
end;


procedure TTestTLSClient.SendCompatibilityCCS;

begin
  if (Length(SessionID)=0) or FCCSSent then
    Exit;
  TLSWritePlainRecord(TLSContentChangeCipherSpec,PByte(TBytes.Create(1)),1,FOutput);
  FCCSSent:=True;
end;


function TTestTLSClient.TakeOutput: TBytes;

begin
  Result:=FOutput.TakeAll;
end;


procedure TTestTLSClient.SendAppData(const aData: TBytes);

var
  lPos, lCount: SizeInt;

begin
  lPos:=0;
  repeat
    lCount:=Length(aData)-lPos;
    if lCount>TLSMaxPlaintext then
      lCount:=TLSMaxPlaintext;
    FWrite.Seal(TLSContentApplicationData,PByte(aData)+lPos,lCount,FOutput);
    Inc(lPos,lCount);
  until lPos>=Length(aData);
end;


procedure TTestTLSClient.SendKeyUpdate(aRequest: Byte);

begin
  FWrite.Seal(TLSContentHandshake,PByte(TBytes.Create(TLSHandshakeKeyUpdate,0,0,1,aRequest)),5,FOutput);
  FWrite.UpdateSecret;
end;


procedure TTestTLSClient.SendAlert(aLevel, aDescription: Byte);

var
  lAlert: TBytes;

begin
  lAlert:=TBytes.Create(aLevel,aDescription);
  if FWrite.Active then
    FWrite.Seal(TLSContentAlert,PByte(lAlert),2,FOutput)
  else
    TLSWritePlainRecord(TLSContentAlert,PByte(lAlert),2,FOutput);
end;


procedure TTestTLSClient.SendProtected(aType: Byte; const aContent: TBytes);

begin
  FWrite.Seal(aType,PByte(aContent),Length(aContent),FOutput);
end;


function TTestTLSClient.TakeAppData: TBytes;

begin
  Result:=FAppData.TakeAll;
end;


end.
