{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Transport-independent TLS 1.3 client connection (RFC 8446): client handshake and server authentication.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Client;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Utils, System.Hash.Tls.Kdf, FpTls.Consts, FpTls.Types, FpTls.Buffers,
  FpTls.RecordLayer, FpTls.KeyExchange, FpTls.Signatures, FpTls.Connection;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fphashutils, fptlskdf, FpTls.Consts, FpTls.Types, FpTls.Buffers, FpTls.RecordLayer, FpTls.KeyExchange,
  FpTls.Signatures, FpTls.Connection;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Decides whether the certificate chain of a server is trusted.
  TTLSCertificateVerifier = class
  public
    // Check aChain (DER, server certificate first) for host aHostName. Raise ETLSError with the alert to send
    // (bad_certificate, unknown_ca, certificate_expired, ...) when the chain is not trusted.
    procedure VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String); virtual; abstract;
  end;

  // Settings shared by client connections.
  TTLSClientConfig = class
  private
    FCipherSuites: TTLSCipherSuites;
    FGroups: TTLSGroups;
    FKeyShareGroups: TTLSGroups;
    FSignatureSchemes: TTLSSignatureSchemes;
    FALPNProtocols: TStringArray;
    FVerifier: TTLSCertificateVerifier;
    FVerifyPeer: Boolean;
    FMinRSABits: Integer;
    FCompatibilityMode: Boolean;
    FSendServerName: Boolean;
  public
    // Configuration with all cipher suites and groups, an x25519 key share, and peer verification on.
    constructor Create;
    // Cipher suites in order of preference.
    property CipherSuites: TTLSCipherSuites read FCipherSuites write FCipherSuites;
    // Key exchange groups offered in supported_groups, in order of preference.
    property Groups: TTLSGroups read FGroups write FGroups;
    // Groups with a key share in the first ClientHello; each must be in Groups.
    property KeyShareGroups: TTLSGroups read FKeyShareGroups write FKeyShareGroups;
    // Signature schemes offered in signature_algorithms; rsa_pkcs1 schemes apply to certificates only.
    property SignatureSchemes: TTLSSignatureSchemes read FSignatureSchemes write FSignatureSchemes;
    // Application protocols offered, in order of preference; empty for no ALPN.
    property ALPNProtocols: TStringArray read FALPNProtocols write FALPNProtocols;
    // Checks the server certificate chain; not owned. Required when VerifyPeer is True.
    property Verifier: TTLSCertificateVerifier read FVerifier write FVerifier;
    // Verify the server certificate chain with Verifier; True by default.
    property VerifyPeer: Boolean read FVerifyPeer write FVerifyPeer;
    // Smallest accepted RSA key of the server certificate in bits; 2048 by default.
    property MinRSABits: Integer read FMinRSABits write FMinRSABits;
    // Send a legacy session ID and a change_cipher_spec record (RFC 8446 appendix D.4); True by default.
    // Ignored in QUIC mode.
    property CompatibilityMode: Boolean read FCompatibilityMode write FCompatibilityMode;
    // Send the server name in the server_name extension; True by default. The verifier gets it either way.
    property SendServerName: Boolean read FSendServerName write FSendServerName;
  end;

  // Handshake message the client waits for.
  TTLSClientStage = (tclStart, tclWaitServerHello, tclWaitEncryptedExtensions, tclWaitCertificate,
    tclWaitCertificateVerify, tclWaitFinished, tclDone);

  // Client side of one TLS 1.3 connection. Start queues the ClientHello; received bytes go in through Feed and
  // bytes to send come out of ReadOutput.
  TTLSClientConnection = class(TTLSConnection)
  private
    FConfig: TTLSClientConfig;
    FStage: TTLSClientStage;
    FKeyShares: array of TTLSKeyExchange;
    FFirstHello: TBytes;
    FSessionID: TBytes;
    FCookie: TBytes;
    FHelloRetry: Boolean;
    FRetrySuite: TTLSCipherSuite;
    FCCSSent: Boolean;
    FHandshakeSecret: TBytes;
    FClientHandshakeSecret: TBytes;
    FServerHandshakeSecret: TBytes;
    FCertificateRequested: Boolean;
    FCertificateRequestContext: TBytes;
    FPeerCertificates: TTLSCertificateChain;
    FPeerKey: TTLSPublicKey;
    FSentExtensions: TTLSWordArray;
    function BuildClientHello: TBytes;
    procedure ProcessServerHello(const aMessage: TBytes);
    procedure ProcessHelloRetryRequest(const aMessage: TBytes; aSuite: TTLSCipherSuite; aGroup: Word;
      const aCookie: TBytes);
    procedure ProcessEncryptedExtensions(const aMessage: TBytes);
    procedure ProcessCertificateRequest(const aMessage: TBytes);
    procedure ProcessCertificate(const aMessage: TBytes);
    procedure ProcessCertificateVerify(const aMessage: TBytes);
    procedure ProcessFinished(const aMessage: TBytes);
    procedure DeriveHandshakeSecrets(const aShared: TBytes);
    procedure SendCompatibilityCCS;
    procedure ClearKeyShares;
    function SuiteFromCode(aCode: Word; out aSuite: TTLSCipherSuite): Boolean;
  protected
    // Process the server handshake flight.
    procedure ProcessHandshakeMessage(const aMessage: TBytes); override;
    // KeyUpdate; NewSessionTicket is ignored.
    procedure ProcessPostHandshakeMessage(const aMessage: TBytes); override;
    // True after the ClientHello until the server Finished.
    function ChangeCipherSpecAllowed: Boolean; override;
    // Wipe the key shares and handshake secrets.
    procedure WipeSecrets; override;
  public
    // Connection to the server aServerName (sent in server_name unless it is an IP address, and checked by the
    // verifier), using aConfig, which outlives the connection.
    constructor Create(aConfig: TTLSClientConfig; const aServerName: String);
    // Queue the ClientHello. ETLSError when the configuration is unusable.
    procedure Start;
    // Handshake progress.
    property Stage: TTLSClientStage read FStage;
    // True when the server sent a HelloRetryRequest.
    property HelloRetry: Boolean read FHelloRetry;
    // Certificate chain sent by the server, server certificate first.
    property PeerCertificates: TTLSCertificateChain read FPeerCertificates;
    // True when the server asked for a client certificate; an empty Certificate message was sent.
    property CertificateRequested: Boolean read FCertificateRequested;
  end;

// True when aHost is an IPv4 or IPv6 address literal.
function TLSIsIPAddress(const aHost: String): Boolean;

implementation

resourcestring
  SErrUnexpectedMessage = 'Unexpected handshake message %d';
  SErrNotStarted = 'Handshake already started';
  SErrNoSuites = 'No cipher suites configured';
  SErrNoGroups = 'No key share groups configured';
  SErrShareGroup = 'Key share group %d is not in Groups';
  SErrNoVerifier = 'Peer verification requested without a certificate verifier';
  SErrServerNameLength = 'Server name of %d bytes';
  SErrALPNLength = 'Application protocol name of %d bytes';
  SErrNoTLS13 = 'Server does not support TLS 1.3';
  SErrServerVersion = 'Server selected version %.4x';
  SErrSessionIDEcho = 'Server did not echo the legacy session ID';
  SErrSuite = 'Server selected cipher suite %.4x, which was not offered';
  SErrRetrySuite = 'Cipher suite differs from the HelloRetryRequest';
  SErrCompression = 'Server selected compression method %d';
  SErrDuplicateExtension = 'Duplicate extension %d';
  SErrUnsolicitedExtension = 'Extension %d was not offered';
  SErrForbiddenExtension = 'Extension %d not allowed in %s';
  SErrMissingKeyShare = 'ServerHello without key_share';
  SErrKeyShareGroup = 'Server key share for group %d, which has no client share';
  SErrSecondRetry = 'Second HelloRetryRequest';
  SErrRetryGroup = 'HelloRetryRequest for group %d, which is not offered or already has a share';
  SErrRetryNoChange = 'HelloRetryRequest that would not change the ClientHello';
  SErrServerNameAck = 'Invalid server_name acknowledgement';
  SErrALPN = 'Server selected application protocol %s, which was not offered';
  SErrALPNList = 'Server ALPN extension does not contain exactly one protocol';
  SErrRequestContext = 'Non-empty certificate_request_context';
  SErrDuplicateRequest = 'Second CertificateRequest';
  SErrNoCertificate = 'Server sent no certificate';
  SErrEmptyCertificate = 'Empty certificate in the chain';
  SErrCertificateExtension = 'Certificate entry extension %d was not requested';
  SErrUnsupportedKey = 'Unsupported public key in the server certificate';
  SErrBadCertificate = 'Malformed server certificate: %s';
  SErrRSAKeySize = 'Server RSA key of %d bits is below the minimum of %d bits';
  SErrVerifier = 'Certificate verification failed: %s';
  SErrScheme = 'Server signature scheme %.4x was not offered or does not fit the key';
  SErrSignature = 'Invalid CertificateVerify signature';
  SErrFinished = 'Server Finished verification failed';
  SErrFinishedLength = 'Finished message of %d bytes';
  SErrTicket = 'Malformed NewSessionTicket';
  SErrMissingExtension = 'Missing extension %s';
  SErrNoALPN = 'Server selected no application protocol';

const
  HelloRetryRandom: array[0..TLSRandomSize-1] of Byte = (
    $CF, $21, $AD, $74, $E5, $9A, $61, $11, $BE, $1D, $8C, $02, $1E, $65, $B8, $91,
    $C2, $A2, $11, $16, $7A, $BB, $8C, $5E, $07, $9E, $09, $E2, $C8, $A8, $33, $9C);
  ServerVerifyContext = 'TLS 1.3, server CertificateVerify';


function TLSIsIPAddress(const aHost: String): Boolean;

var
  I: Integer;

begin
  if aHost='' then
    Exit(False);
  if Pos(':',aHost)>0 then
    Exit(True);
  for I:=1 to Length(aHost) do
    if not (aHost[I] in ['0'..'9','.']) then
      Exit(False);
  Result:=True;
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


// Add aType to aSeen; ETLSError (illegal_parameter) when it is already there.
procedure AddExtension(var aSeen: TTLSWordArray; aType: Word);

var
  lCount: Integer;

begin
  if TLSContainsWord(aSeen,aType) then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrDuplicateExtension,[aType]);
  lCount:=Length(aSeen);
  SetLength(aSeen,lCount+1);
  aSeen[lCount]:=aType;
end;


{ TTLSClientConfig }

constructor TTLSClientConfig.Create;

begin
  inherited Create;
  FCipherSuites:=[tcsChaCha20Poly1305SHA256,tcsAES128GCMSHA256,tcsAES256GCMSHA384];
  FGroups:=[tgX25519MLKEM768,tgX25519,tgSecp256r1,tgSecp384r1];
  FKeyShareGroups:=[tgX25519MLKEM768,tgX25519];
  FSignatureSchemes:=[TLSSigEcdsaSecp256r1Sha256,TLSSigEcdsaSecp384r1Sha384,TLSSigRsaPssRsaeSha256,
    TLSSigRsaPssRsaeSha384,TLSSigRsaPssRsaeSha512,TLSSigRsaPkcs1Sha256,TLSSigRsaPkcs1Sha384,TLSSigRsaPkcs1Sha512];
  FVerifyPeer:=True;
  FMinRSABits:=2048;
  FCompatibilityMode:=True;
  FSendServerName:=True;
end;


{ TTLSClientConnection }

constructor TTLSClientConnection.Create(aConfig: TTLSClientConfig; const aServerName: String);

begin
  inherited Create;
  FConfig:=aConfig;
  FServerName:=aServerName;
end;


procedure TTLSClientConnection.ClearKeyShares;

var
  I: Integer;

begin
  for I:=0 to Length(FKeyShares)-1 do
    FKeyShares[I].Clear;
  FKeyShares:=nil;
end;


procedure TTLSClientConnection.WipeSecrets;

begin
  ClearKeyShares;
  TLSWipe(FHandshakeSecret);
  TLSWipe(FClientHandshakeSecret);
  TLSWipe(FServerHandshakeSecret);
end;


function TTLSClientConnection.ChangeCipherSpecAllowed: Boolean;

begin
  Result:=FStage in [tclWaitServerHello..tclWaitFinished];
end;


function TTLSClientConnection.SuiteFromCode(aCode: Word; out aSuite: TTLSCipherSuite): Boolean;

var
  I: Integer;

begin
  for I:=0 to Length(FConfig.CipherSuites)-1 do
    if TLSCipherSuiteCode(FConfig.CipherSuites[I])=aCode then
      begin
      aSuite:=FConfig.CipherSuites[I];
      Exit(True);
      end;
  aSuite:=Low(TTLSCipherSuite);
  Result:=False;
end;


function TTLSClientConnection.BuildClientHello: TBytes;

var
  W: TTLSWriter;
  lExts, lExt, lList, lItem: SizeInt;
  I: Integer;
  lName: AnsiString;
  lShare: TBytes;

  procedure BeginExtension(aType: Word);

  begin
    W.AddU16(aType);
    lExt:=W.BeginVector(2);
    if not TLSContainsWord(FSentExtensions,aType) then
      AddExtension(FSentExtensions,aType);
  end;

begin
  W.Init;
  W.AddU16(TLSVersion12);
  W.AddBytes(FClientRandom);
  lItem:=W.BeginVector(1);
  W.AddBytes(FSessionID);
  W.EndVector(lItem,1);
  lList:=W.BeginVector(2);
  for I:=0 to Length(FConfig.CipherSuites)-1 do
    W.AddU16(TLSCipherSuiteCode(FConfig.CipherSuites[I]));
  W.EndVector(lList,2);
  W.AddU8(1);
  W.AddU8(0);
  lExts:=W.BeginVector(2);
  if FConfig.SendServerName and (FServerName<>'') and not TLSIsIPAddress(FServerName) then
    begin
    lName:=AnsiString(FServerName);
    BeginExtension(TLSExtServerName);
    lList:=W.BeginVector(2);
    W.AddU8(0);
    lItem:=W.BeginVector(2);
    W.AddBytes(PByte(PAnsiChar(lName)),Length(lName));
    W.EndVector(lItem,2);
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  BeginExtension(TLSExtSupportedVersions);
  lList:=W.BeginVector(1);
  W.AddU16(TLSVersion13);
  W.EndVector(lList,1);
  W.EndVector(lExt,2);
  BeginExtension(TLSExtSupportedGroups);
  lList:=W.BeginVector(2);
  for I:=0 to Length(FConfig.Groups)-1 do
    W.AddU16(TLSGroupCode(FConfig.Groups[I]));
  W.EndVector(lList,2);
  W.EndVector(lExt,2);
  BeginExtension(TLSExtSignatureAlgorithms);
  lList:=W.BeginVector(2);
  for I:=0 to Length(FConfig.SignatureSchemes)-1 do
    W.AddU16(FConfig.SignatureSchemes[I]);
  W.EndVector(lList,2);
  W.EndVector(lExt,2);
  BeginExtension(TLSExtKeyShare);
  lList:=W.BeginVector(2);
  for I:=0 to Length(FKeyShares)-1 do
    begin
    W.AddU16(TLSGroupCode(FKeyShares[I].Group));
    lItem:=W.BeginVector(2);
    lShare:=FKeyShares[I].PublicShare;
    W.AddBytes(lShare);
    W.EndVector(lItem,2);
    end;
  W.EndVector(lList,2);
  W.EndVector(lExt,2);
  if Length(FConfig.ALPNProtocols)>0 then
    begin
    BeginExtension(TLSExtALPN);
    lList:=W.BeginVector(2);
    for I:=0 to Length(FConfig.ALPNProtocols)-1 do
      begin
      lName:=AnsiString(FConfig.ALPNProtocols[I]);
      lItem:=W.BeginVector(1);
      W.AddBytes(PByte(PAnsiChar(lName)),Length(lName));
      W.EndVector(lItem,1);
      end;
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  if FQuic then
    begin
    BeginExtension(TLSExtQuicTransportParameters);
    W.AddBytes(FQuicParams);
    W.EndVector(lExt,2);
    end;
  if Length(FCookie)>0 then
    begin
    BeginExtension(TLSExtCookie);
    lItem:=W.BeginVector(2);
    W.AddBytes(FCookie);
    W.EndVector(lItem,2);
    W.EndVector(lExt,2);
    end;
  W.EndVector(lExts,2);
  Result:=HandshakeMessage(TLSHandshakeClientHello,W.Data);
end;


procedure TTLSClientConnection.Start;

var
  I, J: Integer;
  lName: AnsiString;

begin
  if FStage<>tclStart then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNotStarted);
  if Length(FConfig.CipherSuites)=0 then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoSuites);
  if Length(FConfig.KeyShareGroups)=0 then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoGroups);
  if FConfig.VerifyPeer and (FConfig.Verifier=nil) then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoVerifier);
  lName:=AnsiString(FServerName);
  if Length(lName)>255 then
    raise ETLSError.CreateAlertFmt(TLSAlertInternalError,SErrServerNameLength,[Length(lName)]);
  for I:=0 to Length(FConfig.ALPNProtocols)-1 do
    if (Length(FConfig.ALPNProtocols[I])=0) or (Length(FConfig.ALPNProtocols[I])>255) then
      raise ETLSError.CreateAlertFmt(TLSAlertInternalError,SErrALPNLength,[Length(FConfig.ALPNProtocols[I])]);
  SetLength(FKeyShares,Length(FConfig.KeyShareGroups));
  for I:=0 to Length(FConfig.KeyShareGroups)-1 do
    begin
    J:=0;
    while (J<Length(FConfig.Groups)) and (FConfig.Groups[J]<>FConfig.KeyShareGroups[I]) do
      Inc(J);
    if J=Length(FConfig.Groups) then
      raise ETLSError.CreateAlertFmt(TLSAlertInternalError,SErrShareGroup,[TLSGroupCode(FConfig.KeyShareGroups[I])]);
    FKeyShares[I]:=Default(TTLSKeyExchange);
    FKeyShares[I].Generate(FConfig.KeyShareGroups[I],@GetRandom);
    end;
  SetLength(FClientRandom,TLSRandomSize);
  GetRandom(PByte(FClientRandom),TLSRandomSize);
  FSessionID:=nil;
  if FConfig.CompatibilityMode and not FQuic then
    begin
    SetLength(FSessionID,32);
    GetRandom(PByte(FSessionID),32);
    end;
  FFirstHello:=BuildClientHello;
  SendHandshakeData(FFirstHello);
  FStage:=tclWaitServerHello;
end;


procedure TTLSClientConnection.SendCompatibilityCCS;

const
  CCS: Byte = 1;

begin
  if not FConfig.CompatibilityMode or FQuic or FCCSSent then
    Exit;
  TLSWritePlainRecord(TLSContentChangeCipherSpec,@CCS,1,FOutput);
  FCCSSent:=True;
end;


procedure TTLSClientConnection.ProcessHandshakeMessage(const aMessage: TBytes);

begin
  case FStage of
    tclWaitServerHello:
      begin
      if aMessage[0]<>TLSHandshakeServerHello then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessServerHello(aMessage);
      CheckKeyChangeBoundary;
      end;
    tclWaitEncryptedExtensions:
      begin
      if aMessage[0]<>TLSHandshakeEncryptedExtensions then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessEncryptedExtensions(aMessage);
      end;
    tclWaitCertificate:
      case aMessage[0] of
        TLSHandshakeCertificateRequest:
          ProcessCertificateRequest(aMessage);
        TLSHandshakeCertificate:
          ProcessCertificate(aMessage);
      else
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      end;
    tclWaitCertificateVerify:
      begin
      if aMessage[0]<>TLSHandshakeCertificateVerify then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessCertificateVerify(aMessage);
      end;
    tclWaitFinished:
      begin
      if aMessage[0]<>TLSHandshakeFinished then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessFinished(aMessage);
      CheckKeyChangeBoundary;
      end;
  else
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
  end;
end;


procedure TTLSClientConnection.ProcessServerHello(const aMessage: TBytes);

var
  R, lVector, lExts, lData, lShareData: TTLSReader;
  lRandom, lEcho, lCookie, lServerShare, lShared: TBytes;
  lSuiteCode, lType, lVersion, lGroupCode: Word;
  lCompression: Byte;
  lSuite: TTLSCipherSuite;
  lSeen: TTLSWordArray;
  lRetry, lHasVersion, lHasShare: Boolean;
  I, lIndex: Integer;

begin
  R.Init(PByte(aMessage)+4,Length(aMessage)-4);
  R.ReadU16;
  lRandom:=R.ReadBytes(TLSRandomSize);
  lRetry:=CompareMem(@lRandom[0],@HelloRetryRandom[0],TLSRandomSize);
  lVector:=R.ReadVector(1);
  lEcho:=lVector.ReadBytes(lVector.Remaining);
  lSuiteCode:=R.ReadU16;
  lCompression:=R.ReadU8;
  if lCompression<>0 then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrCompression,[lCompression]);
  if R.AtEnd then
    raise ETLSError.CreateAlert(TLSAlertProtocolVersion,SErrNoTLS13);
  lExts:=R.ReadVector(2);
  R.ExpectEnd;
  lSeen:=nil;
  lHasVersion:=False;
  lHasShare:=False;
  lGroupCode:=0;
  lServerShare:=nil;
  lCookie:=nil;
  while not lExts.AtEnd do
    begin
    lType:=lExts.ReadU16;
    lData:=lExts.ReadVector(2);
    AddExtension(lSeen,lType);
    case lType of
      TLSExtSupportedVersions:
        begin
        lVersion:=lData.ReadU16;
        lData.ExpectEnd;
        if lVersion<>TLSVersion13 then
          raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrServerVersion,[lVersion]);
        lHasVersion:=True;
        end;
      TLSExtKeyShare:
        begin
        lGroupCode:=lData.ReadU16;
        if not lRetry then
          begin
          lShareData:=lData.ReadVector(2);
          lServerShare:=lShareData.ReadBytes(lShareData.Remaining);
          end;
        lData.ExpectEnd;
        lHasShare:=True;
        end;
      TLSExtCookie:
        begin
        if not lRetry then
          raise ETLSError.CreateAlertFmt(TLSAlertUnsupportedExtension,SErrUnsolicitedExtension,[lType]);
        lVector:=lData.ReadVector(2);
        lCookie:=lVector.ReadBytes(lVector.Remaining);
        lData.ExpectEnd;
        if Length(lCookie)=0 then
          raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrForbiddenExtension,[lType,'HelloRetryRequest']);
        end;
    else
      if TLSContainsWord(FSentExtensions,lType) then
        raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrForbiddenExtension,[lType,'ServerHello'])
      else
        raise ETLSError.CreateAlertFmt(TLSAlertUnsupportedExtension,SErrUnsolicitedExtension,[lType]);
    end;
    end;
  if not lHasVersion then
    raise ETLSError.CreateAlert(TLSAlertProtocolVersion,SErrNoTLS13);
  if not TLSSameBytes(lEcho,FSessionID) then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrSessionIDEcho);
  if not SuiteFromCode(lSuiteCode,lSuite) then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrSuite,[lSuiteCode]);
  if lRetry then
    begin
    ProcessHelloRetryRequest(aMessage,lSuite,lGroupCode,lCookie);
    Exit;
    end;
  if FHelloRetry and (lSuite<>FRetrySuite) then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetrySuite);
  if not lHasShare then
    raise ETLSError.CreateAlert(TLSAlertMissingExtension,SErrMissingKeyShare);
  lIndex:=-1;
  for I:=0 to Length(FKeyShares)-1 do
    if TLSGroupCode(FKeyShares[I].Group)=lGroupCode then
      lIndex:=I;
  if lIndex<0 then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareGroup,[lGroupCode]);
  FSuite:=lSuite;
  FHash:=TLSCipherSuiteHash(FSuite);
  FGroup:=FKeyShares[lIndex].Group;
  if not FHelloRetry then
    begin
    FTranscript.Init(FHash);
    FTranscript.Update(FFirstHello);
    end;
  FTranscript.Update(aMessage);
  lShared:=nil;
  try
    lShared:=FKeyShares[lIndex].SharedSecret(lServerShare);
    ClearKeyShares;
    DeriveHandshakeSecrets(lShared);
  finally
    TLSWipe(lShared);
  end;
  FStage:=tclWaitEncryptedExtensions;
end;


procedure TTLSClientConnection.ProcessHelloRetryRequest(const aMessage: TBytes; aSuite: TTLSCipherSuite;
  aGroup: Word; const aCookie: TBytes);

var
  lGroup: TTLSGroup;
  lKnown: Boolean;
  lHash: TBytes;
  lHeader: array[0..3] of Byte;
  lHello: TBytes;
  I: Integer;

begin
  if FHelloRetry then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrSecondRetry);
  if (aGroup=0) and (Length(aCookie)=0) then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetryNoChange);
  if aGroup<>0 then
    begin
    lKnown:=TLSGroupFromCode(aGroup,lGroup);
    if lKnown then
      begin
      lKnown:=False;
      for I:=0 to Length(FConfig.Groups)-1 do
        if FConfig.Groups[I]=lGroup then
          lKnown:=True;
      for I:=0 to Length(FKeyShares)-1 do
        if FKeyShares[I].Group=lGroup then
          lKnown:=False;
      end;
    if not lKnown then
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrRetryGroup,[aGroup]);
    ClearKeyShares;
    SetLength(FKeyShares,1);
    FKeyShares[0]:=Default(TTLSKeyExchange);
    FKeyShares[0].Generate(lGroup,@GetRandom);
    end;
  FHelloRetry:=True;
  FRetrySuite:=aSuite;
  FHash:=TLSCipherSuiteHash(aSuite);
  FCookie:=aCookie;
  FTranscript.Init(FHash);
  lHash:=TTLS.Hash(FHash,FFirstHello);
  lHeader[0]:=TLSHandshakeMessageHash;
  lHeader[1]:=0;
  lHeader[2]:=0;
  lHeader[3]:=Length(lHash);
  FTranscript.Update(@lHeader[0],4);
  FTranscript.Update(lHash);
  FTranscript.Update(aMessage);
  lHello:=BuildClientHello;
  FTranscript.Update(lHello);
  SendCompatibilityCCS;
  SendHandshakeData(lHello);
end;


procedure TTLSClientConnection.DeriveHandshakeSecrets(const aShared: TBytes);

var
  lZeros, lEarly, lDerived: TBytes;

begin
  lZeros:=nil;
  SetLength(lZeros,TTLS.HashLength(FHash));
  lEarly:=TTLS.HkdfExtract(FHash,nil,lZeros);
  try
    lDerived:=TTLS.DeriveSecret(FHash,lEarly,'derived',TTLS.Hash(FHash,nil));
    FHandshakeSecret:=TTLS.HkdfExtract(FHash,lDerived,aShared);
    FClientHandshakeSecret:=TTLS.DeriveSecret(FHash,FHandshakeSecret,'c hs traffic',FTranscript.Value);
    FServerHandshakeSecret:=TTLS.DeriveSecret(FHash,FHandshakeSecret,'s hs traffic',FTranscript.Value);
  finally
    TLSWipe(lEarly);
    TLSWipe(lDerived);
  end;
  KeyLog('CLIENT_HANDSHAKE_TRAFFIC_SECRET',FClientHandshakeSecret);
  KeyLog('SERVER_HANDSHAKE_TRAFFIC_SECRET',FServerHandshakeSecret);
  SetReadSecret(FServerHandshakeSecret);
end;


procedure TTLSClientConnection.ProcessEncryptedExtensions(const aMessage: TBytes);

var
  R, lExts, lData, lList, lName: TTLSReader;
  lSeen: TTLSWordArray;
  lType: Word;
  lProtocol: String;
  I: Integer;
  lFound: Boolean;

begin
  R.Init(PByte(aMessage)+4,Length(aMessage)-4);
  lExts:=R.ReadVector(2);
  R.ExpectEnd;
  lSeen:=nil;
  while not lExts.AtEnd do
    begin
    lType:=lExts.ReadU16;
    lData:=lExts.ReadVector(2);
    AddExtension(lSeen,lType);
    if not TLSContainsWord(FSentExtensions,lType) then
      raise ETLSError.CreateAlertFmt(TLSAlertUnsupportedExtension,SErrUnsolicitedExtension,[lType]);
    case lType of
      TLSExtServerName:
        if not lData.AtEnd then
          raise ETLSError.CreateAlert(TLSAlertDecodeError,SErrServerNameAck);
      TLSExtSupportedGroups:
        ;
      TLSExtALPN:
        begin
        lList:=lData.ReadVector(2);
        lData.ExpectEnd;
        lName:=lList.ReadVector(1);
        if not lList.AtEnd or lName.AtEnd then
          raise ETLSError.CreateAlert(TLSAlertDecodeError,SErrALPNList);
        SetString(lProtocol,PAnsiChar(lName.Current),lName.Remaining);
        lFound:=False;
        for I:=0 to Length(FConfig.ALPNProtocols)-1 do
          if FConfig.ALPNProtocols[I]=lProtocol then
            lFound:=True;
        if not lFound then
          raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrALPN,[lProtocol]);
        FALPNProtocol:=lProtocol;
        end;
      TLSExtQuicTransportParameters:
        SetPeerQuicParams(lData.ReadBytes(lData.Remaining));
    else
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrForbiddenExtension,[lType,'EncryptedExtensions']);
    end;
    end;
  if FQuic then
    begin
    if not FHasPeerQuicParams then
      raise ETLSError.CreateAlertFmt(TLSAlertMissingExtension,SErrMissingExtension,['quic_transport_parameters']);
    if (Length(FConfig.ALPNProtocols)>0) and (FALPNProtocol='') then
      raise ETLSError.CreateAlert(TLSAlertNoApplicationProtocol,SErrNoALPN);
    end;
  FTranscript.Update(aMessage);
  FStage:=tclWaitCertificate;
end;


procedure TTLSClientConnection.ProcessCertificateRequest(const aMessage: TBytes);

var
  R, lVector: TTLSReader;

begin
  if FCertificateRequested then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrDuplicateRequest);
  R.Init(PByte(aMessage)+4,Length(aMessage)-4);
  lVector:=R.ReadVector(1);
  FCertificateRequestContext:=lVector.ReadBytes(lVector.Remaining);
  R.ReadVector(2);
  R.ExpectEnd;
  FCertificateRequested:=True;
  FTranscript.Update(aMessage);
end;


procedure TTLSClientConnection.ProcessCertificate(const aMessage: TBytes);

var
  R, lContext, lList, lData, lExts: TTLSReader;
  lCount: Integer;
  lChain: TTLSCertificateChain;

begin
  R.Init(PByte(aMessage)+4,Length(aMessage)-4);
  lContext:=R.ReadVector(1);
  if not lContext.AtEnd then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRequestContext);
  lList:=R.ReadVector(3);
  R.ExpectEnd;
  lChain:=nil;
  while not lList.AtEnd do
    begin
    lData:=lList.ReadVector(3);
    if lData.AtEnd then
      raise ETLSError.CreateAlert(TLSAlertDecodeError,SErrEmptyCertificate);
    lCount:=Length(lChain);
    SetLength(lChain,lCount+1);
    lChain[lCount]:=lData.ReadBytes(lData.Remaining);
    lExts:=lList.ReadVector(2);
    if not lExts.AtEnd then
      raise ETLSError.CreateAlertFmt(TLSAlertUnsupportedExtension,SErrCertificateExtension,[lExts.ReadU16]);
    end;
  if Length(lChain)=0 then
    raise ETLSError.CreateAlert(TLSAlertDecodeError,SErrNoCertificate);
  FPeerCertificates:=lChain;
  try
    FPeerKey.LoadFromCertificate(lChain[0]);
  except
    on E: ETLSError do
      raise;
    on E: Exception do
      raise ETLSError.CreateAlertFmt(TLSAlertBadCertificate,SErrBadCertificate,[E.Message]);
  end;
  if FPeerKey.KeyType=tpkNone then
    raise ETLSError.CreateAlert(TLSAlertUnsupportedCertificate,SErrUnsupportedKey);
  if (FPeerKey.KeyType=tpkRSA) and (FPeerKey.KeyBits<FConfig.MinRSABits) then
    raise ETLSError.CreateAlertFmt(TLSAlertInsufficientSecurity,SErrRSAKeySize,[FPeerKey.KeyBits,FConfig.MinRSABits]);
  if FConfig.VerifyPeer then
    try
      FConfig.Verifier.VerifyChain(lChain,FServerName);
    except
      on E: ETLSError do
        raise;
      on E: Exception do
        raise ETLSError.CreateAlertFmt(TLSAlertBadCertificate,SErrVerifier,[E.Message]);
    end;
  FTranscript.Update(aMessage);
  FStage:=tclWaitCertificateVerify;
end;


procedure TTLSClientConnection.ProcessCertificateVerify(const aMessage: TBytes);

var
  R, lVector: TTLSReader;
  W: TTLSWriter;
  lScheme: Word;
  lSignature: TBytes;
  I: Integer;

begin
  R.Init(PByte(aMessage)+4,Length(aMessage)-4);
  lScheme:=R.ReadU16;
  lVector:=R.ReadVector(2);
  lSignature:=lVector.ReadBytes(lVector.Remaining);
  R.ExpectEnd;
  if not TLSContainsWord(FConfig.SignatureSchemes,lScheme) or not TLSHandshakeScheme(lScheme)
     or not FPeerKey.SupportsScheme(lScheme) then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrScheme,[lScheme]);
  W.Init;
  for I:=1 to 64 do
    W.AddU8($20);
  W.AddBytes(PByte(PAnsiChar(ServerVerifyContext)),Length(ServerVerifyContext));
  W.AddU8(0);
  W.AddBytes(FTranscript.Value);
  if not FPeerKey.VerifyScheme(lScheme,W.Data,lSignature) then
    raise ETLSError.CreateAlert(TLSAlertDecryptError,SErrSignature);
  FScheme:=lScheme;
  FTranscript.Update(aMessage);
  FStage:=tclWaitFinished;
end;


procedure TTLSClientConnection.ProcessFinished(const aMessage: TBytes);

var
  lExpected, lFlightHash, lDerived, lMaster, lClientApp, lServerApp, lCertificate, lFinished: TBytes;
  lZeros: TBytes;
  W: TTLSWriter;
  lPos: SizeInt;

begin
  lExpected:=TTLS.FinishedVerifyData(FHash,FServerHandshakeSecret,FTranscript.Value);
  if Length(aMessage)-4<>Length(lExpected) then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrFinishedLength,[Length(aMessage)-4]);
  if not ConstantTimeEqual(@aMessage[4],@lExpected[0],Length(lExpected)) then
    raise ETLSError.CreateAlert(TLSAlertDecryptError,SErrFinished);
  FTranscript.Update(aMessage);
  lFlightHash:=FTranscript.Value;
  lZeros:=nil;
  SetLength(lZeros,TTLS.HashLength(FHash));
  lDerived:=nil;
  lMaster:=nil;
  lClientApp:=nil;
  lServerApp:=nil;
  try
    lDerived:=TTLS.DeriveSecret(FHash,FHandshakeSecret,'derived',TTLS.Hash(FHash,nil));
    lMaster:=TTLS.HkdfExtract(FHash,lDerived,lZeros);
    lClientApp:=TTLS.DeriveSecret(FHash,lMaster,'c ap traffic',lFlightHash);
    lServerApp:=TTLS.DeriveSecret(FHash,lMaster,'s ap traffic',lFlightHash);
    KeyLog('CLIENT_TRAFFIC_SECRET_0',lClientApp);
    KeyLog('SERVER_TRAFFIC_SECRET_0',lServerApp);
    SendCompatibilityCCS;
    SetWriteSecret(FClientHandshakeSecret);
    if FCertificateRequested then
      begin
      W.Init;
      W.AddU8(TLSHandshakeCertificate);
      lPos:=W.BeginVector(3);
      W.AddU8(Length(FCertificateRequestContext));
      W.AddBytes(FCertificateRequestContext);
      W.AddU8(0);
      W.AddU8(0);
      W.AddU8(0);
      W.EndVector(lPos,3);
      lCertificate:=W.Data;
      FTranscript.Update(lCertificate);
      SendHandshakeData(lCertificate);
      end;
    lFinished:=HandshakeMessage(TLSHandshakeFinished,
      TTLS.FinishedVerifyData(FHash,FClientHandshakeSecret,FTranscript.Value));
    SendHandshakeData(lFinished);
    SetWriteSecret(lClientApp);
    SetReadSecret(lServerApp);
  finally
    TLSWipe(lDerived);
    TLSWipe(lMaster);
    TLSWipe(lClientApp);
    TLSWipe(lServerApp);
  end;
  WipeSecrets;
  FStage:=tclDone;
  HandshakeFinished;
end;


procedure TTLSClientConnection.ProcessPostHandshakeMessage(const aMessage: TBytes);

var
  R, lVector: TTLSReader;

begin
  if aMessage[0]<>TLSHandshakeNewSessionTicket then
    begin
    inherited ProcessPostHandshakeMessage(aMessage);
    Exit;
    end;
  try
    R.Init(PByte(aMessage)+4,Length(aMessage)-4);
    // ticket_lifetime, ticket_age_add
    R.ReadBytes(8);
    R.ReadVector(1);
    lVector:=R.ReadVector(2);
    if lVector.AtEnd then
      raise ETLSError.CreateAlert(TLSAlertDecodeError,SErrTicket);
    R.ReadVector(2);
    R.ExpectEnd;
  except
    on E: ETLSError do
      raise ETLSError.CreateAlert(TLSAlertDecodeError,SErrTicket);
  end;
end;


end.
