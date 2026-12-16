{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Transport-independent TLS 1.3 server connection (RFC 8446): server handshake.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Server;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Utils, System.Hash.Tls.Kdf, FpTls.Consts, FpTls.Types, FpTls.Buffers,
  FpTls.RecordLayer, FpTls.KeyExchange, FpTls.Connection;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fphashutils, fptlskdf, FpTls.Consts, FpTls.Types, FpTls.Buffers, FpTls.RecordLayer, FpTls.KeyExchange,
  FpTls.Connection;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Certificate chain and private key of a server.
  TTLSServerCredentials = class
  public
    // DER certificates, the server certificate first.
    function CertificateChain: TTLSCertificateChain; virtual; abstract;
    // Signature schemes the private key can produce, preferred first.
    function SignatureSchemes: TTLSSignatureSchemes; virtual; abstract;
    // Signature of aData with aScheme (one of SignatureSchemes) as sent in CertificateVerify.
    function Sign(aScheme: Word; const aData: TBytes): TBytes; virtual; abstract;
  end;

  // Settings shared by the connections of one server.
  TTLSServerConfig = class
  private
    FCredentials: TTLSServerCredentials;
    FCipherSuites: TTLSCipherSuites;
    FGroups: TTLSGroups;
    FALPNProtocols: TStringArray;
    FStrictRetryOrder: Boolean;
  public
    // Configuration with all cipher suites and groups, ChaCha20-Poly1305 and x25519 preferred.
    constructor Create;
    // Certificate and key; not owned.
    property Credentials: TTLSServerCredentials read FCredentials write FCredentials;
    // Cipher suites in order of preference.
    property CipherSuites: TTLSCipherSuites read FCipherSuites write FCipherSuites;
    // Key exchange groups in order of preference.
    property Groups: TTLSGroups read FGroups write FGroups;
    // Application protocols in order of preference; empty to ignore ALPN.
    property ALPNProtocols: TStringArray read FALPNProtocols write FALPNProtocols;
    // Reject a second ClientHello whose extensions are in a different order from the first; False by default.
    property StrictRetryOrder: Boolean read FStrictRetryOrder write FStrictRetryOrder;
  end;

  // Key share of a ClientHello.
  TTLSKeyShareEntry = record
    Group: Word;
    Key: TBytes;
  end;

  // Extension of a ClientHello as received.
  TTLSHelloExtension = record
    ExtType: Word;
    Data: TBytes;
  end;

  // Fields and extensions of a ClientHello.
  TTLSClientHello = record
    Extensions: array of TTLSHelloExtension;
    LegacyVersion: Word;
    Random: TBytes;
    SessionID: TBytes;
    CipherSuites: TTLSWordArray;
    NullCompressionOnly: Boolean;
    SupportsTLS13: Boolean;
    HasGroups: Boolean;
    Groups: TTLSWordArray;
    HasKeyShares: Boolean;
    KeyShares: array of TTLSKeyShareEntry;
    HasSignatureSchemes: Boolean;
    SignatureSchemes: TTLSWordArray;
    ServerName: String;
    HasALPN: Boolean;
    ALPNProtocols: TStringArray;
    HasEarlyData: Boolean;
    HasQuicParams: Boolean;
    QuicParams: TBytes;
  end;

  // Handshake message the server waits for.
  TTLSServerStage = (tssWaitClientHello, tssWaitClientHello2, tssWaitFinished, tssDone);

  // Server side of one TLS 1.3 connection. Received bytes go in through Feed; bytes to send come out of ReadOutput.
  TTLSServerConnection = class(TTLSConnection)
  private
    FConfig: TTLSServerConfig;
    FStage: TTLSServerStage;
    FSessionID: TBytes;
    FFirstHello: TTLSClientHello;
    FClientHandshakeSecret: TBytes;
    FClientAppSecret: TBytes;
    FExpectedFinished: TBytes;
    FCCSSent: Boolean;
    FSkipEarlyData: Boolean;
    FEarlyDataBudget: Integer;
    procedure ProcessClientHello(const aMessage: TBytes);
    procedure ProcessFinished(const aMessage: TBytes);
    function SelectParameters(const aHello: TTLSClientHello): Integer;
    procedure SendHelloRetryRequest(const aClientHello: TBytes);
    procedure SendServerFlight(const aClientShare: TBytes);
    procedure SendCompatibilityCCS;
    function BuildServerHello(const aRandom: TBytes; aRetry: Boolean; const aKeyShare: TBytes): TBytes;
    function BuildEncryptedExtensionsMessage: TBytes;
    function BuildCertificate: TBytes;
    function BuildCertificateVerify: TBytes;
    procedure AddMessage(var aWriter: TTLSWriter; const aMessage: TBytes);
  protected
    // Process ClientHello and the client Finished.
    procedure ProcessHandshakeMessage(const aMessage: TBytes); override;
    // True after the first ClientHello until the client Finished.
    function ChangeCipherSpecAllowed: Boolean; override;
    // Skip rejected 0-RTT records within the early data budget.
    function SkipRecord(aLen: Integer): Boolean; override;
    // Stop skipping 0-RTT records.
    procedure RecordDecrypted; override;
    // Wipe the client traffic secrets.
    procedure WipeSecrets; override;
    // Extensions of the EncryptedExtensions message without the length prefix: the server_name acknowledgement
    // when the client sent a server name, the selected application protocol, and in QUIC mode the transport
    // parameters.
    function BuildEncryptedExtensions: TBytes; virtual;
  public
    // Connection using aConfig, which outlives the connection.
    constructor Create(aConfig: TTLSServerConfig);
    // Handshake progress.
    property Stage: TTLSServerStage read FStage;
  end;

// Parse the ClientHello message aMessage (with its 4-byte header). ETLSError when it is malformed.
function TLSParseClientHello(const aMessage: TBytes): TTLSClientHello;

implementation

resourcestring
  SErrUnexpectedMessage = 'Unexpected handshake message %d';
  SErrSessionIDLength = 'Session ID of %d bytes';
  SErrEmptyList = 'Empty or odd-length list in %s';
  SErrDuplicateExtension = 'Duplicate extension %d';
  SErrPskNotLast = 'pre_shared_key is not the last extension';
  SErrDuplicateKeyShare = 'Duplicate key share for group %d';
  SErrKeyShareGroup = 'Key share for group %d not in supported_groups';
  SErrEmptyValue = 'Empty value in %s';
  SErrNoTLS13 = 'Client does not support TLS 1.3';
  SErrLegacyVersion = 'ClientHello legacy_version %.4x';
  SErrCompression = 'Compression methods other than null offered';
  SErrMissingExtension = 'Missing extension %s';
  SErrNoCipherSuite = 'No shared cipher suite';
  SErrNoGroup = 'No shared key exchange group';
  SErrNoSignatureScheme = 'No shared signature scheme';
  SErrNoALPN = 'No shared application protocol';
  SErrNoCredentials = 'No server certificate configured';
  SErrRetryEarlyData = 'early_data in the second ClientHello';
  SErrRetrySessionID = 'Session ID changed in the second ClientHello';
  SErrRetrySuite = 'Selected cipher suite missing from the second ClientHello';
  SErrRetryKeyShare = 'No key share for the requested group in the second ClientHello';
  SErrRetryChanged = 'Second ClientHello differs from the first beyond the allowed changes';
  SErrSignature = 'Signing CertificateVerify failed';
  SErrFinished = 'Client Finished verification failed';
  SErrFinishedLength = 'Finished message of %d bytes';
  SErrQuicSessionID = 'Legacy session ID in a QUIC ClientHello';

const
  HelloRetryRandom: array[0..TLSRandomSize-1] of Byte = (
    $CF, $21, $AD, $74, $E5, $9A, $61, $11, $BE, $1D, $8C, $02, $1E, $65, $B8, $91,
    $C2, $A2, $11, $16, $7A, $BB, $8C, $5E, $07, $9E, $09, $E2, $C8, $A8, $33, $9C);
  CertificateVerifyContext = 'TLS 1.3, server CertificateVerify';
  // Bytes of rejected 0-RTT records skipped before failing.
  EarlyDataBudget = 16*TLSMaxCiphertext;


// Index of the key share for aGroup in aHello, -1 when none.
function FindKeyShare(const aHello: TTLSClientHello; aGroup: Word): Integer;

var
  I: Integer;

begin
  Result:=-1;
  for I:=0 to Length(aHello.KeyShares)-1 do
    if aHello.KeyShares[I].Group=aGroup then
      Exit(I);
end;


// Extensions of aHello other than those a second ClientHello may change (RFC 8446 section 4.1.2).
function FixedExtensions(const aHello: TTLSClientHello): TTLSClientHello;

var
  I, lCount: Integer;

begin
  Result:=Default(TTLSClientHello);
  for I:=0 to Length(aHello.Extensions)-1 do
    if not (aHello.Extensions[I].ExtType in [TLSExtKeyShare,TLSExtEarlyData,TLSExtCookie,TLSExtPadding,
       TLSExtPreSharedKey]) then
      begin
      lCount:=Length(Result.Extensions);
      SetLength(Result.Extensions,lCount+1);
      Result.Extensions[lCount]:=aHello.Extensions[I];
      end;
end;


// True when aSecond repeats aFirst except for the changes allowed after a HelloRetryRequest;
// aSameOrder also requires the extensions in the same order.
function SameRetryHello(const aFirst, aSecond: TTLSClientHello; aSameOrder: Boolean): Boolean;

var
  lFirst, lSecond: TTLSClientHello;
  I, J: Integer;

begin
  Result:=(aFirst.LegacyVersion=aSecond.LegacyVersion) and TLSSameBytes(aFirst.Random,aSecond.Random)
    and (aFirst.NullCompressionOnly=aSecond.NullCompressionOnly)
    and (Length(aFirst.CipherSuites)=Length(aSecond.CipherSuites));
  if not Result then
    Exit;
  for I:=0 to Length(aFirst.CipherSuites)-1 do
    if aFirst.CipherSuites[I]<>aSecond.CipherSuites[I] then
      Exit(False);
  lFirst:=FixedExtensions(aFirst);
  lSecond:=FixedExtensions(aSecond);
  if Length(lFirst.Extensions)<>Length(lSecond.Extensions) then
    Exit(False);
  for I:=0 to Length(lFirst.Extensions)-1 do
    begin
    if aSameOrder then
      J:=I
    else
      begin
      J:=0;
      while (J<Length(lSecond.Extensions)) and (lSecond.Extensions[J].ExtType<>lFirst.Extensions[I].ExtType) do
        Inc(J);
      end;
    if (J=Length(lSecond.Extensions)) or (lSecond.Extensions[J].ExtType<>lFirst.Extensions[I].ExtType)
       or not TLSSameBytes(lFirst.Extensions[I].Data,lSecond.Extensions[J].Data) then
      Exit(False);
    end;
end;


// Words of a non-empty, even-length list with a length prefix of aLenSize bytes.
function ReadWordList(var aReader: TTLSReader; aLenSize: Integer; const aName: String): TTLSWordArray;

var
  lList: TTLSReader;
  I: Integer;

begin
  lList:=aReader.ReadVector(aLenSize);
  if (lList.Remaining=0) or Odd(lList.Remaining) then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrEmptyList,[aName]);
  Result:=nil;
  SetLength(Result,lList.Remaining div 2);
  for I:=0 to Length(Result)-1 do
    Result[I]:=lList.ReadU16;
end;


function TLSParseClientHello(const aMessage: TBytes): TTLSClientHello;

var
  lReader, lVector, lExtensions, lData, lList, lName, lRaw: TTLSReader;
  lSeen: TTLSWordArray;
  lType: Word;
  lNameType: Byte;
  lPskSeen: Boolean;
  lCount: Integer;
  lVersions: TTLSWordArray;
  lEntry: TTLSKeyShareEntry;

begin
  Result:=Default(TTLSClientHello);
  lReader.Init(PByte(aMessage)+4,Length(aMessage)-4);
  Result.LegacyVersion:=lReader.ReadU16;
  Result.Random:=lReader.ReadBytes(TLSRandomSize);
  lVector:=lReader.ReadVector(1);
  if lVector.Remaining>32 then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrSessionIDLength,[lVector.Remaining]);
  Result.SessionID:=lVector.ReadBytes(lVector.Remaining);
  Result.CipherSuites:=ReadWordList(lReader,2,'cipher_suites');
  lVector:=lReader.ReadVector(1);
  if lVector.Remaining=0 then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrEmptyList,['compression_methods']);
  Result.NullCompressionOnly:=(lVector.Remaining=1) and (lVector.ReadU8=0);
  if lReader.AtEnd then
    Exit;
  lExtensions:=lReader.ReadVector(2);
  lReader.ExpectEnd;
  lSeen:=nil;
  lPskSeen:=False;
  while not lExtensions.AtEnd do
    begin
    lType:=lExtensions.ReadU16;
    lData:=lExtensions.ReadVector(2);
    if TLSContainsWord(lSeen,lType) then
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrDuplicateExtension,[lType]);
    if lPskSeen then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrPskNotLast);
    lCount:=Length(lSeen);
    SetLength(lSeen,lCount+1);
    lSeen[lCount]:=lType;
    lRaw:=lData;
    SetLength(Result.Extensions,lCount+1);
    Result.Extensions[lCount].ExtType:=lType;
    Result.Extensions[lCount].Data:=lRaw.ReadBytes(lRaw.Remaining);
    case lType of
      TLSExtSupportedVersions:
        begin
        lVersions:=ReadWordList(lData,1,'supported_versions');
        lData.ExpectEnd;
        Result.SupportsTLS13:=TLSContainsWord(lVersions,TLSVersion13);
        end;
      TLSExtSupportedGroups:
        begin
        Result.Groups:=ReadWordList(lData,2,'supported_groups');
        lData.ExpectEnd;
        Result.HasGroups:=True;
        end;
      TLSExtSignatureAlgorithms:
        begin
        Result.SignatureSchemes:=ReadWordList(lData,2,'signature_algorithms');
        lData.ExpectEnd;
        Result.HasSignatureSchemes:=True;
        end;
      TLSExtKeyShare:
        begin
        lList:=lData.ReadVector(2);
        lData.ExpectEnd;
        while not lList.AtEnd do
          begin
          lEntry.Group:=lList.ReadU16;
          lVector:=lList.ReadVector(2);
          if lVector.Remaining=0 then
            raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrEmptyValue,['key_share']);
          lEntry.Key:=lVector.ReadBytes(lVector.Remaining);
          if FindKeyShare(Result,lEntry.Group)>=0 then
            raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrDuplicateKeyShare,[lEntry.Group]);
          lCount:=Length(Result.KeyShares);
          SetLength(Result.KeyShares,lCount+1);
          Result.KeyShares[lCount]:=lEntry;
          end;
        Result.HasKeyShares:=True;
        end;
      TLSExtServerName:
        begin
        lList:=lData.ReadVector(2);
        lData.ExpectEnd;
        if lList.AtEnd then
          raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrEmptyList,['server_name']);
        while not lList.AtEnd do
          begin
          lNameType:=lList.ReadU8;
          lName:=lList.ReadVector(2);
          if lName.Remaining=0 then
            raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrEmptyValue,['server_name']);
          if (lNameType=0) and (Result.ServerName='') then
            SetString(Result.ServerName,PAnsiChar(lName.Current),lName.Remaining);
          end;
        end;
      TLSExtALPN:
        begin
        lList:=lData.ReadVector(2);
        lData.ExpectEnd;
        if lList.AtEnd then
          raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrEmptyList,['application_layer_protocol_negotiation']);
        while not lList.AtEnd do
          begin
          lName:=lList.ReadVector(1);
          if lName.Remaining=0 then
            raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrEmptyValue,['application_layer_protocol_negotiation']);
          lCount:=Length(Result.ALPNProtocols);
          SetLength(Result.ALPNProtocols,lCount+1);
          SetString(Result.ALPNProtocols[lCount],PAnsiChar(lName.Current),lName.Remaining);
          end;
        Result.HasALPN:=True;
        end;
      TLSExtEarlyData:
        Result.HasEarlyData:=True;
      TLSExtQuicTransportParameters:
        begin
        Result.HasQuicParams:=True;
        Result.QuicParams:=lData.ReadBytes(lData.Remaining);
        end;
      TLSExtPreSharedKey:
        lPskSeen:=True;
    end;
    end;
end;


{ TTLSServerConfig }

constructor TTLSServerConfig.Create;

begin
  inherited Create;
  FCipherSuites:=[tcsChaCha20Poly1305SHA256,tcsAES128GCMSHA256,tcsAES256GCMSHA384];
  FGroups:=[tgX25519,tgSecp256r1,tgSecp384r1];
end;


{ TTLSServerConnection }

constructor TTLSServerConnection.Create(aConfig: TTLSServerConfig);

begin
  inherited Create;
  FConfig:=aConfig;
end;


procedure TTLSServerConnection.WipeSecrets;

begin
  TLSWipe(FClientHandshakeSecret);
  TLSWipe(FClientAppSecret);
  TLSWipe(FExpectedFinished);
end;


function TTLSServerConnection.ChangeCipherSpecAllowed: Boolean;

begin
  Result:=FStage in [tssWaitClientHello2,tssWaitFinished];
end;


function TTLSServerConnection.SkipRecord(aLen: Integer): Boolean;

begin
  Result:=FSkipEarlyData and (aLen<=FEarlyDataBudget);
  if Result then
    Dec(FEarlyDataBudget,aLen);
end;


procedure TTLSServerConnection.RecordDecrypted;

begin
  FSkipEarlyData:=False;
end;


procedure TTLSServerConnection.ProcessHandshakeMessage(const aMessage: TBytes);

begin
  case FStage of
    tssWaitClientHello, tssWaitClientHello2:
      begin
      if aMessage[0]<>TLSHandshakeClientHello then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessClientHello(aMessage);
      end;
    tssWaitFinished:
      begin
      if aMessage[0]<>TLSHandshakeFinished then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessFinished(aMessage);
      end;
  else
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
  end;
  CheckKeyChangeBoundary;
end;


function TTLSServerConnection.SelectParameters(const aHello: TTLSClientHello): Integer;

var
  I, J: Integer;
  lSchemes: TTLSSignatureSchemes;
  lFound: Boolean;

begin
  if FConfig.Credentials=nil then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoCredentials);
  lFound:=False;
  for I:=0 to Length(FConfig.CipherSuites)-1 do
    if TLSContainsWord(aHello.CipherSuites,TLSCipherSuiteCode(FConfig.CipherSuites[I])) then
      begin
      FSuite:=FConfig.CipherSuites[I];
      FHash:=TLSCipherSuiteHash(FSuite);
      lFound:=True;
      Break;
      end;
  if not lFound then
    raise ETLSError.CreateAlert(TLSAlertHandshakeFailure,SErrNoCipherSuite);
  lFound:=False;
  lSchemes:=FConfig.Credentials.SignatureSchemes;
  for I:=0 to Length(lSchemes)-1 do
    if TLSContainsWord(aHello.SignatureSchemes,lSchemes[I]) then
      begin
      FScheme:=lSchemes[I];
      lFound:=True;
      Break;
      end;
  if not lFound then
    raise ETLSError.CreateAlert(TLSAlertHandshakeFailure,SErrNoSignatureScheme);
  FServerName:=aHello.ServerName;
  if FQuic and (Length(FConfig.ALPNProtocols)>0) and not aHello.HasALPN then
    raise ETLSError.CreateAlert(TLSAlertNoApplicationProtocol,SErrNoALPN);
  if (Length(FConfig.ALPNProtocols)>0) and aHello.HasALPN then
    begin
    for I:=0 to Length(FConfig.ALPNProtocols)-1 do
      begin
      for J:=0 to Length(aHello.ALPNProtocols)-1 do
        if aHello.ALPNProtocols[J]=FConfig.ALPNProtocols[I] then
          begin
          FALPNProtocol:=FConfig.ALPNProtocols[I];
          Break;
          end;
      if FALPNProtocol<>'' then
        Break;
      end;
    if FALPNProtocol='' then
      raise ETLSError.CreateAlert(TLSAlertNoApplicationProtocol,SErrNoALPN);
    end;
  for I:=0 to Length(FConfig.Groups)-1 do
    begin
    Result:=FindKeyShare(aHello,TLSGroupCode(FConfig.Groups[I]));
    if Result>=0 then
      begin
      FGroup:=FConfig.Groups[I];
      Exit;
      end;
    end;
  for I:=0 to Length(FConfig.Groups)-1 do
    if TLSContainsWord(aHello.Groups,TLSGroupCode(FConfig.Groups[I])) then
      begin
      FGroup:=FConfig.Groups[I];
      Exit(-1);
      end;
  raise ETLSError.CreateAlert(TLSAlertHandshakeFailure,SErrNoGroup);
end;


procedure TTLSServerConnection.ProcessClientHello(const aMessage: TBytes);

var
  lHello: TTLSClientHello;
  lShare, I: Integer;

begin
  lHello:=TLSParseClientHello(aMessage);
  if lHello.LegacyVersion<=TLSVersionSSL30 then
    raise ETLSError.CreateAlertFmt(TLSAlertProtocolVersion,SErrLegacyVersion,[lHello.LegacyVersion]);
  if not lHello.SupportsTLS13 then
    raise ETLSError.CreateAlert(TLSAlertProtocolVersion,SErrNoTLS13);
  if not lHello.NullCompressionOnly then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrCompression);
  if not lHello.HasSignatureSchemes then
    raise ETLSError.CreateAlertFmt(TLSAlertMissingExtension,SErrMissingExtension,['signature_algorithms']);
  if not lHello.HasGroups then
    raise ETLSError.CreateAlertFmt(TLSAlertMissingExtension,SErrMissingExtension,['supported_groups']);
  if not lHello.HasKeyShares then
    raise ETLSError.CreateAlertFmt(TLSAlertMissingExtension,SErrMissingExtension,['key_share']);
  for I:=0 to Length(lHello.KeyShares)-1 do
    if not TLSContainsWord(lHello.Groups,lHello.KeyShares[I].Group) then
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareGroup,[lHello.KeyShares[I].Group]);
  if FQuic then
    begin
    if not lHello.HasQuicParams then
      raise ETLSError.CreateAlertFmt(TLSAlertMissingExtension,SErrMissingExtension,['quic_transport_parameters']);
    if Length(lHello.SessionID)>0 then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrQuicSessionID);
    SetPeerQuicParams(lHello.QuicParams);
    end;
  if FStage=tssWaitClientHello then
    begin
    FClientRandom:=lHello.Random;
    FSessionID:=lHello.SessionID;
    lShare:=SelectParameters(lHello);
    FTranscript.Init(FHash);
    FSkipEarlyData:=lHello.HasEarlyData;
    FEarlyDataBudget:=EarlyDataBudget;
    if lShare<0 then
      begin
      FFirstHello:=lHello;
      SendHelloRetryRequest(aMessage);
      FStage:=tssWaitClientHello2;
      Exit;
      end;
    end
  else
    begin
    if lHello.HasEarlyData then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetryEarlyData);
    if (Length(lHello.SessionID)<>Length(FSessionID))
       or ((Length(FSessionID)>0) and not ConstantTimeEqual(@lHello.SessionID[0],@FSessionID[0],Length(FSessionID))) then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetrySessionID);
    if not TLSContainsWord(lHello.CipherSuites,TLSCipherSuiteCode(FSuite)) then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetrySuite);
    if not SameRetryHello(FFirstHello,lHello,FConfig.StrictRetryOrder) then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetryChanged);
    lShare:=FindKeyShare(lHello,TLSGroupCode(FGroup));
    if lShare<0 then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetryKeyShare);
    FSkipEarlyData:=False;
    end;
  FTranscript.Update(aMessage);
  SendServerFlight(lHello.KeyShares[lShare].Key);
end;


procedure TTLSServerConnection.AddMessage(var aWriter: TTLSWriter; const aMessage: TBytes);

begin
  aWriter.AddBytes(aMessage);
  FTranscript.Update(aMessage);
end;


function TTLSServerConnection.BuildServerHello(const aRandom: TBytes; aRetry: Boolean; const aKeyShare: TBytes): TBytes;

var
  W: TTLSWriter;
  lBody, lExtensions, lExt, lShare: SizeInt;

begin
  W.Init;
  W.AddU8(TLSHandshakeServerHello);
  lBody:=W.BeginVector(3);
  W.AddU16(TLSVersion12);
  W.AddBytes(aRandom);
  lExt:=W.BeginVector(1);
  W.AddBytes(FSessionID);
  W.EndVector(lExt,1);
  W.AddU16(TLSCipherSuiteCode(FSuite));
  W.AddU8(0);
  lExtensions:=W.BeginVector(2);
  W.AddU16(TLSExtKeyShare);
  lExt:=W.BeginVector(2);
  W.AddU16(TLSGroupCode(FGroup));
  if not aRetry then
    begin
    lShare:=W.BeginVector(2);
    W.AddBytes(aKeyShare);
    W.EndVector(lShare,2);
    end;
  W.EndVector(lExt,2);
  W.AddU16(TLSExtSupportedVersions);
  lExt:=W.BeginVector(2);
  W.AddU16(TLSVersion13);
  W.EndVector(lExt,2);
  W.EndVector(lExtensions,2);
  W.EndVector(lBody,3);
  Result:=W.Data;
end;


procedure TTLSServerConnection.SendHelloRetryRequest(const aClientHello: TBytes);

var
  lHeader: array[0..3] of Byte;
  lHash, lRandom, lRetry: TBytes;

begin
  lHash:=TTLS.Hash(FHash,aClientHello);
  lHeader[0]:=TLSHandshakeMessageHash;
  lHeader[1]:=0;
  lHeader[2]:=0;
  lHeader[3]:=Length(lHash);
  FTranscript.Update(@lHeader[0],4);
  FTranscript.Update(lHash);
  lRandom:=nil;
  SetLength(lRandom,TLSRandomSize);
  Move(HelloRetryRandom[0],lRandom[0],TLSRandomSize);
  lRetry:=BuildServerHello(lRandom,True,nil);
  FTranscript.Update(lRetry);
  SendHandshakeData(lRetry);
  SendCompatibilityCCS;
end;


procedure TTLSServerConnection.SendCompatibilityCCS;

const
  CCS: Byte = 1;

begin
  if (Length(FSessionID)=0) or FCCSSent then
    Exit;
  TLSWritePlainRecord(TLSContentChangeCipherSpec,@CCS,1,FOutput);
  FCCSSent:=True;
end;


function TTLSServerConnection.BuildEncryptedExtensions: TBytes;

var
  W: TTLSWriter;
  lList, lName, lExt: SizeInt;

begin
  W.Init;
  if FServerName<>'' then
    begin
    W.AddU16(TLSExtServerName);
    W.AddU16(0);
    end;
  if FALPNProtocol<>'' then
    begin
    W.AddU16(TLSExtALPN);
    lExt:=W.BeginVector(2);
    lList:=W.BeginVector(2);
    lName:=W.BeginVector(1);
    W.AddBytes(PByte(PAnsiChar(FALPNProtocol)),Length(FALPNProtocol));
    W.EndVector(lName,1);
    W.EndVector(lList,2);
    W.EndVector(lExt,2);
    end;
  if FQuic then
    begin
    W.AddU16(TLSExtQuicTransportParameters);
    lExt:=W.BeginVector(2);
    W.AddBytes(FQuicParams);
    W.EndVector(lExt,2);
    end;
  Result:=W.Data;
end;


function TTLSServerConnection.BuildEncryptedExtensionsMessage: TBytes;

var
  W: TTLSWriter;
  lBody, lList: SizeInt;

begin
  W.Init;
  W.AddU8(TLSHandshakeEncryptedExtensions);
  lBody:=W.BeginVector(3);
  lList:=W.BeginVector(2);
  W.AddBytes(BuildEncryptedExtensions);
  W.EndVector(lList,2);
  W.EndVector(lBody,3);
  Result:=W.Data;
end;


function TTLSServerConnection.BuildCertificate: TBytes;

var
  W: TTLSWriter;
  lChain: TTLSCertificateChain;
  lBody, lList, lEntry: SizeInt;
  I: Integer;

begin
  lChain:=FConfig.Credentials.CertificateChain;
  if Length(lChain)=0 then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoCredentials);
  W.Init;
  W.AddU8(TLSHandshakeCertificate);
  lBody:=W.BeginVector(3);
  W.AddU8(0);
  lList:=W.BeginVector(3);
  for I:=0 to Length(lChain)-1 do
    begin
    lEntry:=W.BeginVector(3);
    W.AddBytes(lChain[I]);
    W.EndVector(lEntry,3);
    W.AddU16(0);
    end;
  W.EndVector(lList,3);
  W.EndVector(lBody,3);
  Result:=W.Data;
end;


function TTLSServerConnection.BuildCertificateVerify: TBytes;

var
  W: TTLSWriter;
  lContent, lSignature: TBytes;
  lBody, lSig: SizeInt;
  I: Integer;

begin
  W.Init;
  for I:=1 to 64 do
    W.AddU8($20);
  W.AddBytes(PByte(PAnsiChar(CertificateVerifyContext)),Length(CertificateVerifyContext));
  W.AddU8(0);
  W.AddBytes(FTranscript.Value);
  lContent:=W.Data;
  lSignature:=FConfig.Credentials.Sign(FScheme,lContent);
  if Length(lSignature)=0 then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrSignature);
  W.Init;
  W.AddU8(TLSHandshakeCertificateVerify);
  lBody:=W.BeginVector(3);
  W.AddU16(FScheme);
  lSig:=W.BeginVector(2);
  W.AddBytes(lSignature);
  W.EndVector(lSig,2);
  W.EndVector(lBody,3);
  Result:=W.Data;
end;


procedure TTLSServerConnection.SendServerFlight(const aClientShare: TBytes);

var
  lRandom, lServerShare, lShared, lZeros, lEmptyHash, lEarly, lDerived, lHandshakeSecret, lServerHandshake: TBytes;
  lMaster, lServerApp, lFlightHash, lVerify, lFinished: TBytes;
  lKeyExchange: TTLSKeyExchange;
  W: TTLSWriter;
  lHashLen: Integer;

begin
  lRandom:=nil;
  SetLength(lRandom,TLSRandomSize);
  GetRandom(PByte(lRandom),TLSRandomSize);
  lShared:=nil;
  lEarly:=nil;
  lDerived:=nil;
  lHandshakeSecret:=nil;
  lServerHandshake:=nil;
  lMaster:=nil;
  lServerApp:=nil;
  lKeyExchange:=Default(TTLSKeyExchange);
  try
    lServerShare:=lKeyExchange.Generate(FGroup,@GetRandom);
    lShared:=lKeyExchange.SharedSecret(aClientShare);
    lKeyExchange.Clear;
    W.Init;
    AddMessage(W,BuildServerHello(lRandom,False,lServerShare));
    SendHandshakeData(W.Data);
    SendCompatibilityCCS;
    lHashLen:=TTLS.HashLength(FHash);
    lZeros:=nil;
    SetLength(lZeros,lHashLen);
    lEmptyHash:=TTLS.Hash(FHash,nil);
    lEarly:=TTLS.HkdfExtract(FHash,nil,lZeros);
    lDerived:=TTLS.DeriveSecret(FHash,lEarly,'derived',lEmptyHash);
    lHandshakeSecret:=TTLS.HkdfExtract(FHash,lDerived,lShared);
    FClientHandshakeSecret:=TTLS.DeriveSecret(FHash,lHandshakeSecret,'c hs traffic',FTranscript.Value);
    lServerHandshake:=TTLS.DeriveSecret(FHash,lHandshakeSecret,'s hs traffic',FTranscript.Value);
    KeyLog('CLIENT_HANDSHAKE_TRAFFIC_SECRET',FClientHandshakeSecret);
    KeyLog('SERVER_HANDSHAKE_TRAFFIC_SECRET',lServerHandshake);
    SetWriteSecret(lServerHandshake);
    W.Init;
    AddMessage(W,BuildEncryptedExtensionsMessage);
    AddMessage(W,BuildCertificate);
    AddMessage(W,BuildCertificateVerify);
    lVerify:=TTLS.FinishedVerifyData(FHash,lServerHandshake,FTranscript.Value);
    lFinished:=nil;
    SetLength(lFinished,4+Length(lVerify));
    lFinished[0]:=TLSHandshakeFinished;
    lFinished[1]:=0;
    lFinished[2]:=0;
    lFinished[3]:=Length(lVerify);
    Move(lVerify[0],lFinished[4],Length(lVerify));
    AddMessage(W,lFinished);
    SendHandshakeData(W.Data);
    lFlightHash:=FTranscript.Value;
    TLSWipe(lDerived);
    lDerived:=TTLS.DeriveSecret(FHash,lHandshakeSecret,'derived',lEmptyHash);
    lMaster:=TTLS.HkdfExtract(FHash,lDerived,lZeros);
    FClientAppSecret:=TTLS.DeriveSecret(FHash,lMaster,'c ap traffic',lFlightHash);
    lServerApp:=TTLS.DeriveSecret(FHash,lMaster,'s ap traffic',lFlightHash);
    KeyLog('CLIENT_TRAFFIC_SECRET_0',FClientAppSecret);
    KeyLog('SERVER_TRAFFIC_SECRET_0',lServerApp);
    FExpectedFinished:=TTLS.FinishedVerifyData(FHash,FClientHandshakeSecret,lFlightHash);
    SetWriteSecret(lServerApp);
    SetReadSecret(FClientHandshakeSecret);
    FStage:=tssWaitFinished;
  finally
    lKeyExchange.Clear;
    TLSWipe(lShared);
    TLSWipe(lEarly);
    TLSWipe(lDerived);
    TLSWipe(lHandshakeSecret);
    TLSWipe(lServerHandshake);
    TLSWipe(lMaster);
    TLSWipe(lServerApp);
  end;
end;


procedure TTLSServerConnection.ProcessFinished(const aMessage: TBytes);

begin
  if Length(aMessage)-4<>Length(FExpectedFinished) then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrFinishedLength,[Length(aMessage)-4]);
  if not ConstantTimeEqual(@aMessage[4],@FExpectedFinished[0],Length(FExpectedFinished)) then
    raise ETLSError.CreateAlert(TLSAlertDecryptError,SErrFinished);
  SetReadSecret(FClientAppSecret);
  WipeSecrets;
  FSkipEarlyData:=False;
  FStage:=tssDone;
  HandshakeFinished;
end;


end.
