{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Transport-independent TLS 1.3 server connection (RFC 8446): handshake, application data, alerts.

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
  System.SysUtils, System.Hash.Utils, System.Hash.Tls.Kdf, System.Hash.X25519, System.Hash.Ecc, System.Hash.Ecc384,
  FpTls.Consts, FpTls.Types, FpTls.Buffers, FpTls.RecordLayer;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fphashutils, fptlskdf, fpx25519, fpecc, fpecc384, FpTls.Consts, FpTls.Types, FpTls.Buffers,
  FpTls.RecordLayer;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Records written with one key before the server sends a KeyUpdate.
  TLSDefaultKeyUpdateLimit = QWord(1) shl 24;

type
  TTLSCertificateChain = array of TBytes;
  TTLSWordArray = array of Word;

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
  end;

  // Connection state: handshake running, established, closed by a close_notify, or failed.
  TTLSConnectionState = (tcsHandshake, tcsConnected, tcsClosed, tcsFailed);
  // Handshake message the server waits for.
  TTLSServerStage = (tssWaitClientHello, tssWaitClientHello2, tssWaitFinished, tssDone);

  // Called for every new traffic secret; aLabel is the NSS key log label.
  TTLSKeyLogEvent = procedure(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes) of object;

  // Server side of one TLS 1.3 connection. Received bytes go in through Feed; bytes to send come out of ReadOutput.
  TTLSServerConnection = class
  private
    FConfig: TTLSServerConfig;
    FState: TTLSConnectionState;
    FStage: TTLSServerStage;
    FInput: TTLSByteQueue;
    FOutput: TTLSByteQueue;
    FAppData: TTLSByteQueue;
    FHandshake: TTLSHandshakeAssembler;
    FReadCipher: TTLSRecordCipher;
    FWriteCipher: TTLSRecordCipher;
    FTranscript: TTLSTranscriptHash;
    FSuite: TTLSCipherSuite;
    FHash: TTLSHashAlgorithm;
    FGroup: TTLSGroup;
    FScheme: Word;
    FClientRandom: TBytes;
    FSessionID: TBytes;
    FFirstHello: TTLSClientHello;
    FClientHandshakeSecret: TBytes;
    FClientAppSecret: TBytes;
    FExpectedFinished: TBytes;
    FServerName: String;
    FALPNProtocol: String;
    FCCSReceived: Boolean;
    FCCSSent: Boolean;
    FPeerClosed: Boolean;
    FCloseSent: Boolean;
    FSkipEarlyData: Boolean;
    FEarlyDataBudget: Integer;
    FAlertSent: Integer;
    FPeerAlert: Integer;
    FErrorMessage: String;
    FKeyUpdateLimit: QWord;
    FOnKeyLog: TTLSKeyLogEvent;
    procedure ProcessRecord(const aHeader: TTLSRecordHeader; const aBody: TBytes);
    procedure ProcessContent(aType: Byte; const aContent: TBytes);
    procedure ProcessChangeCipherSpec(const aBody: TBytes);
    procedure ProcessAlert(const aContent: TBytes);
    procedure ProcessHandshake(const aMessage: TBytes);
    procedure ProcessClientHello(const aMessage: TBytes);
    procedure ProcessFinished(const aMessage: TBytes);
    procedure ProcessKeyUpdate(const aMessage: TBytes);
    function SelectParameters(const aHello: TTLSClientHello): Integer;
    procedure SendHelloRetryRequest(const aClientHello: TBytes);
    procedure SendServerFlight(const aClientShare: TBytes);
    procedure SendCompatibilityCCS;
    procedure SendHandshakeData(const aData: TBytes);
    procedure SendKeyUpdate(aRequest: Byte);
    procedure SendAlert(aLevel, aDescription: Byte);
    function BuildServerHello(const aRandom: TBytes; aRetry: Boolean; const aKeyShare: TBytes): TBytes;
    function BuildEncryptedExtensionsMessage: TBytes;
    function BuildCertificate: TBytes;
    function BuildCertificateVerify: TBytes;
    function ComputeSharedSecret(const aClientShare: TBytes; out aServerShare: TBytes): TBytes;
    procedure AddMessage(var aWriter: TTLSWriter; const aMessage: TBytes);
    procedure KeyLog(const aLabel: String; const aSecret: TBytes);
    procedure Fail(aAlert: Byte; const aMessage: String);
  protected
    // Extensions of the EncryptedExtensions message without the length prefix: the server_name acknowledgement
    // when the client sent a server name, and the selected application protocol.
    function BuildEncryptedExtensions: TBytes; virtual;
    // Fill aCount bytes at aBuffer with random bytes; the server random and the x25519 key come from here.
    procedure GetRandom(aBuffer: PByte; aCount: Integer); virtual;
  public
    // Connection using aConfig, which outlives the connection.
    constructor Create(aConfig: TTLSServerConfig);
    // Wipe secrets and release the connection.
    destructor Destroy; override;
    // Process aLen bytes received from the client. A protocol error queues an alert and sets State to tcsFailed.
    procedure Feed(aData: PByte; aLen: SizeInt); overload;
    // Process bytes received from the client.
    procedure Feed(const aData: TBytes); overload;
    // Number of bytes waiting to be sent to the client.
    function OutputPending: SizeInt;
    // Move up to aLen bytes to send to the client into aBuffer; returns the number moved.
    function ReadOutput(aBuffer: PByte; aLen: SizeInt): SizeInt;
    // Remove and return all bytes waiting to be sent.
    function TakeOutput: TBytes;
    // Number of decrypted application data bytes waiting to be read.
    function ApplicationDataAvailable: SizeInt;
    // Move up to aLen decrypted application data bytes into aBuffer; returns the number moved.
    function ReadApplicationData(aBuffer: PByte; aLen: SizeInt): SizeInt;
    // Encrypt aLen bytes of application data for the client. ETLSError when the connection is not established.
    procedure WriteApplicationData(aData: PByte; aLen: SizeInt); overload;
    // Encrypt application data for the client. ETLSError when the connection is not established.
    procedure WriteApplicationData(const aData: TBytes); overload;
    // Queue a KeyUpdate and switch to the next write key; with aRequestPeer the client is asked to update its
    // write key too. ETLSError when the connection is not established.
    procedure UpdateKeys(aRequestPeer: Boolean = False);
    // Queue a close_notify alert; no application data can be written afterwards.
    procedure Close;
    // Connection state.
    property State: TTLSConnectionState read FState;
    // Handshake progress.
    property Stage: TTLSServerStage read FStage;
    // True once a close_notify was received.
    property PeerClosed: Boolean read FPeerClosed;
    // Alert description sent on failure, -1 when none.
    property AlertSent: Integer read FAlertSent;
    // Fatal alert description received, -1 when none.
    property PeerAlert: Integer read FPeerAlert;
    // Reason of the failure.
    property ErrorMessage: String read FErrorMessage;
    // Negotiated cipher suite.
    property CipherSuite: TTLSCipherSuite read FSuite;
    // Negotiated key exchange group.
    property Group: TTLSGroup read FGroup;
    // Negotiated signature scheme.
    property SignatureScheme: Word read FScheme;
    // Host name sent by the client, empty when none.
    property ServerName: String read FServerName;
    // Selected application protocol, empty when none.
    property ALPNProtocol: String read FALPNProtocol;
    // Records written with one key before a KeyUpdate is sent.
    property KeyUpdateLimit: QWord read FKeyUpdateLimit write FKeyUpdateLimit;
    // Called with each traffic secret.
    property OnKeyLog: TTLSKeyLogEvent read FOnKeyLog write FOnKeyLog;
  end;

// Parse the ClientHello message aMessage (with its 4-byte header). ETLSError when it is malformed.
function TLSParseClientHello(const aMessage: TBytes): TTLSClientHello;

implementation

resourcestring
  SErrUnexpectedRecord = 'Unexpected record of content type %d';
  SErrUnexpectedMessage = 'Unexpected handshake message %d';
  SErrBadRecordMac = 'Record authentication failed';
  SErrBadCCS = 'Invalid change_cipher_spec record';
  SErrEmptyFragment = 'Empty handshake record';
  SErrEmptyAlert = 'Empty alert record';
  SErrInterleaved = 'Record interleaved with a fragmented handshake message';
  SErrKeyChangeBoundary = 'Handshake data after a key change';
  SErrAppDataEarly = 'Application data before the handshake finished';
  SErrAlertLength = 'Alert record of %d bytes';
  SErrPeerAlert = 'Alert received: %s';
  SErrPeerClosed = 'Connection closed by the client during the handshake';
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
  SErrKeyShareSize = 'Invalid key share of %d bytes';
  SErrKeyShareValue = 'Invalid key share value';
  SErrKeyGeneration = 'Key pair generation failed';
  SErrSignature = 'Signing CertificateVerify failed';
  SErrFinished = 'Client Finished verification failed';
  SErrFinishedLength = 'Finished message of %d bytes';
  SErrKeyUpdate = 'Invalid KeyUpdate request %d';
  SErrNotConnected = 'Connection is not established';

const
  HelloRetryRandom: array[0..TLSRandomSize-1] of Byte = (
    $CF, $21, $AD, $74, $E5, $9A, $61, $11, $BE, $1D, $8C, $02, $1E, $65, $B8, $91,
    $C2, $A2, $11, $16, $7A, $BB, $8C, $5E, $07, $9E, $09, $E2, $C8, $A8, $33, $9C);
  CertificateVerifyContext = 'TLS 1.3, server CertificateVerify';
  // Bytes of rejected 0-RTT records skipped before failing.
  EarlyDataBudget = 16*TLSMaxCiphertext;


// Zero and release aBytes.
procedure Wipe(var aBytes: TBytes);

begin
  if Length(aBytes)>0 then
    FillChar(aBytes[0],Length(aBytes),0);
  aBytes:=nil;
end;


// True when aList contains aValue.
function ContainsWord(const aList: TTLSWordArray; aValue: Word): Boolean;

var
  I: Integer;

begin
  Result:=False;
  for I:=0 to Length(aList)-1 do
    if aList[I]=aValue then
      Exit(True);
end;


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


// True when aA and aB hold the same bytes.
function SameBytes(const aA, aB: TBytes): Boolean;

begin
  Result:=(Length(aA)=Length(aB)) and ((Length(aA)=0) or CompareMem(@aA[0],@aB[0],Length(aA)));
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
  Result:=(aFirst.LegacyVersion=aSecond.LegacyVersion) and SameBytes(aFirst.Random,aSecond.Random)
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
       or not SameBytes(lFirst.Extensions[I].Data,lSecond.Extensions[J].Data) then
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
    if ContainsWord(lSeen,lType) then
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
        Result.SupportsTLS13:=ContainsWord(lVersions,TLSVersion13);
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
  FInput:=TTLSByteQueue.Create;
  FOutput:=TTLSByteQueue.Create;
  FAppData:=TTLSByteQueue.Create;
  FHandshake:=TTLSHandshakeAssembler.Create;
  FReadCipher:=TTLSRecordCipher.Create;
  FWriteCipher:=TTLSRecordCipher.Create;
  FAlertSent:=-1;
  FPeerAlert:=-1;
  FKeyUpdateLimit:=TLSDefaultKeyUpdateLimit;
end;


destructor TTLSServerConnection.Destroy;

begin
  Wipe(FClientHandshakeSecret);
  Wipe(FClientAppSecret);
  Wipe(FExpectedFinished);
  FTranscript.Clear;
  FreeAndNil(FReadCipher);
  FreeAndNil(FWriteCipher);
  FreeAndNil(FHandshake);
  FreeAndNil(FAppData);
  FreeAndNil(FOutput);
  FreeAndNil(FInput);
  inherited Destroy;
end;


procedure TTLSServerConnection.GetRandom(aBuffer: PByte; aCount: Integer);

begin
  SecureRandomBytes(aBuffer,aCount);
end;


procedure TTLSServerConnection.Feed(aData: PByte; aLen: SizeInt);

var
  lHeader: TTLSRecordHeader;
  lBody: TBytes;

begin
  if (FState=tcsFailed) or FPeerClosed then
    Exit;
  FInput.Append(aData,aLen);
  try
    while (FState<>tcsFailed) and not FPeerClosed and TLSNextRecord(FInput,lHeader,lBody) do
      ProcessRecord(lHeader,lBody);
  except
    on E: ETLSError do
      Fail(E.Alert,E.Message);
    on E: Exception do
      Fail(TLSAlertInternalError,E.Message);
  end;
end;


procedure TTLSServerConnection.Feed(const aData: TBytes);

begin
  Feed(PByte(aData),Length(aData));
end;


procedure TTLSServerConnection.ProcessRecord(const aHeader: TTLSRecordHeader; const aBody: TBytes);

var
  lType: Byte;
  lContent: TBytes;

begin
  case aHeader[0] of
    TLSContentChangeCipherSpec:
      ProcessChangeCipherSpec(aBody);
    TLSContentApplicationData:
      if FReadCipher.Active then
        begin
        if not FReadCipher.Open(aHeader,PByte(aBody),Length(aBody),lType,lContent) then
          begin
          if FSkipEarlyData and (Length(aBody)<=FEarlyDataBudget) then
            begin
            Dec(FEarlyDataBudget,Length(aBody));
            Exit;
            end;
          raise ETLSError.CreateAlert(TLSAlertBadRecordMac,SErrBadRecordMac);
          end;
        FSkipEarlyData:=False;
        ProcessContent(lType,lContent);
        end
      else if FSkipEarlyData and (Length(aBody)<=FEarlyDataBudget) then
        Dec(FEarlyDataBudget,Length(aBody))
      else
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aHeader[0]]);
    TLSContentAlert:
      if FReadCipher.Active and (FStage<>tssWaitFinished) then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aHeader[0]])
      else
        ProcessContent(aHeader[0],aBody);
    TLSContentHandshake:
      if FReadCipher.Active then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aHeader[0]])
      else
        ProcessContent(aHeader[0],aBody);
  else
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aHeader[0]]);
  end;
end;


procedure TTLSServerConnection.ProcessChangeCipherSpec(const aBody: TBytes);

begin
  if (Length(aBody)<>1) or (aBody[0]<>1) or FCCSReceived or not (FStage in [tssWaitClientHello2,tssWaitFinished])
     or not FHandshake.IsEmpty then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrBadCCS);
  FCCSReceived:=True;
end;


procedure TTLSServerConnection.ProcessContent(aType: Byte; const aContent: TBytes);

var
  lMessage: TBytes;

begin
  case aType of
    TLSContentHandshake:
      begin
      if Length(aContent)=0 then
        raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrEmptyFragment);
      FHandshake.Append(PByte(aContent),Length(aContent));
      while (FState<>tcsFailed) and FHandshake.NextMessage(lMessage) do
        ProcessHandshake(lMessage);
      end;
    TLSContentAlert:
      begin
      if not FHandshake.IsEmpty then
        raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrInterleaved);
      if Length(aContent)=0 then
        raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrEmptyAlert);
      ProcessAlert(aContent);
      end;
    TLSContentApplicationData:
      begin
      if not FHandshake.IsEmpty then
        raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrInterleaved);
      if FStage<>tssDone then
        raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrAppDataEarly);
      FAppData.Append(aContent);
      end;
  else
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aType]);
  end;
end;


procedure TTLSServerConnection.ProcessAlert(const aContent: TBytes);

begin
  if Length(aContent)<>2 then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrAlertLength,[Length(aContent)]);
  case aContent[1] of
    TLSAlertCloseNotify:
      begin
      FPeerClosed:=True;
      if FStage<>tssDone then
        begin
        FErrorMessage:=SErrPeerClosed;
        FState:=tcsFailed;
        end
      else
        FState:=tcsClosed;
      end;
    TLSAlertUserCanceled:
      ;
  else
    FPeerAlert:=aContent[1];
    FErrorMessage:=Format(SErrPeerAlert,[TLSAlertName(aContent[1])]);
    FState:=tcsFailed;
  end;
end;


procedure TTLSServerConnection.ProcessHandshake(const aMessage: TBytes);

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
    tssDone:
      begin
      if aMessage[0]<>TLSHandshakeKeyUpdate then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
      ProcessKeyUpdate(aMessage);
      end;
  end;
  if not FHandshake.IsEmpty then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrKeyChangeBoundary);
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
    if ContainsWord(aHello.CipherSuites,TLSCipherSuiteCode(FConfig.CipherSuites[I])) then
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
    if ContainsWord(aHello.SignatureSchemes,lSchemes[I]) then
      begin
      FScheme:=lSchemes[I];
      lFound:=True;
      Break;
      end;
  if not lFound then
    raise ETLSError.CreateAlert(TLSAlertHandshakeFailure,SErrNoSignatureScheme);
  FServerName:=aHello.ServerName;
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
    if ContainsWord(aHello.Groups,TLSGroupCode(FConfig.Groups[I])) then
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
    if not ContainsWord(lHello.Groups,lHello.KeyShares[I].Group) then
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareGroup,[lHello.KeyShares[I].Group]);
  if FStage=tssWaitClientHello then
    begin
    FClientRandom:=lHello.Random;
    FSessionID:=lHello.SessionID;
    lShare:=SelectParameters(lHello);
    FTranscript.Init(FHash);
    if lShare<0 then
      begin
      FFirstHello:=lHello;
      SendHelloRetryRequest(aMessage);
      FSkipEarlyData:=lHello.HasEarlyData;
      FEarlyDataBudget:=EarlyDataBudget;
      FStage:=tssWaitClientHello2;
      Exit;
      end;
    FSkipEarlyData:=lHello.HasEarlyData;
    FEarlyDataBudget:=EarlyDataBudget;
    end
  else
    begin
    if lHello.HasEarlyData then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetryEarlyData);
    if (Length(lHello.SessionID)<>Length(FSessionID))
       or ((Length(FSessionID)>0) and not ConstantTimeEqual(@lHello.SessionID[0],@FSessionID[0],Length(FSessionID))) then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrRetrySessionID);
    if not ContainsWord(lHello.CipherSuites,TLSCipherSuiteCode(FSuite)) then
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
  TLSWritePlainRecord(TLSContentHandshake,PByte(lRetry),Length(lRetry),FOutput);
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


// ECDH on secp384r1: shared secret for the uncompressed point aClientShare, and the server point in aServerShare.
function Secp384r1SharedSecret(const aClientShare: TBytes; out aServerShare: TBytes): TBytes;

var
  lPeer, lPublic: TEcc384PublicKey;
  lPrivate: TEcc384PrivateKey;
  lSecret: TEcc384SecretKey;
  lOK: Boolean;

begin
  Result:=nil;
  aServerShare:=nil;
  if Length(aClientShare)<>1+2*ECC384_BYTES then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aClientShare)]);
  if not Ecc384ImportX963(PByte(aClientShare),Length(aClientShare),lPeer) then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
  if not Ecc384MakeKey(lPublic,lPrivate) then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
  try
    lOK:=Ecdh384SharedSecret(lPeer,lPrivate,lSecret);
    if lOK then
      begin
      SetLength(Result,SizeOf(lSecret));
      Move(lSecret[0],Result[0],SizeOf(lSecret));
      end;
  finally
    FillChar(lPrivate,SizeOf(lPrivate),0);
    FillChar(lSecret,SizeOf(lSecret),0);
  end;
  if not lOK then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
  SetLength(aServerShare,1+2*ECC384_BYTES);
  if not Ecc384ExportX963(lPublic,PByte(aServerShare),Length(aServerShare)) then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
end;


function TTLSServerConnection.ComputeSharedSecret(const aClientShare: TBytes; out aServerShare: TBytes): TBytes;

var
  lPrivate, lPublic, lPeer, lSecret: TX25519Key;
  lEccPeer, lEccPublic: TEccPublicKey;
  lEccPrivate: TEccPrivateKey;
  lEccSecret: TEccSecretKey;
  lOK: Boolean;

begin
  Result:=nil;
  aServerShare:=nil;
  if FGroup=tgX25519 then
    begin
    if not TX25519.KeyFromBytes(aClientShare,lPeer) then
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aClientShare)]);
    GetRandom(@lPrivate[0],X25519KeySize);
    try
      TX25519.PublicKey(lPrivate,lPublic);
      lOK:=TX25519.SharedSecret(lPrivate,lPeer,lSecret);
      if lOK then
        Result:=TX25519.KeyToBytes(lSecret);
    finally
      FillChar(lPrivate,SizeOf(lPrivate),0);
      FillChar(lSecret,SizeOf(lSecret),0);
    end;
    if not lOK then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
    aServerShare:=TX25519.KeyToBytes(lPublic);
    end
  else if FGroup=tgSecp384r1 then
    Result:=Secp384r1SharedSecret(aClientShare,aServerShare)
  else
    begin
    if Length(aClientShare)<>1+2*ECC_BYTES then
      raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aClientShare)]);
    if not EccImportX963(PByteBuffer(PByte(aClientShare)),Length(aClientShare),lEccPeer) then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
    if not EccMakeKey(lEccPublic,lEccPrivate) then
      raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
    try
      lOK:=EcdhSharedSecret(lEccPeer,lEccPrivate,lEccSecret);
      if lOK then
        begin
        SetLength(Result,SizeOf(lEccSecret));
        Move(lEccSecret[0],Result[0],SizeOf(lEccSecret));
        end;
    finally
      FillChar(lEccPrivate,SizeOf(lEccPrivate),0);
      FillChar(lEccSecret,SizeOf(lEccSecret),0);
    end;
    if not lOK then
      raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
    SetLength(aServerShare,1+2*ECC_BYTES);
    if not EccExportX963(lEccPublic,PByteBuffer(PByte(aServerShare)),Length(aServerShare)) then
      raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
    end;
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


procedure TTLSServerConnection.SendHandshakeData(const aData: TBytes);

var
  lPos, lCount: SizeInt;

begin
  lPos:=0;
  while lPos<Length(aData) do
    begin
    lCount:=Length(aData)-lPos;
    if lCount>TLSMaxPlaintext then
      lCount:=TLSMaxPlaintext;
    if FWriteCipher.Active then
      FWriteCipher.Seal(TLSContentHandshake,@aData[lPos],lCount,FOutput)
    else
      TLSWritePlainRecord(TLSContentHandshake,@aData[lPos],lCount,FOutput);
    Inc(lPos,lCount);
    end;
end;


procedure TTLSServerConnection.KeyLog(const aLabel: String; const aSecret: TBytes);

begin
  if Assigned(FOnKeyLog) then
    FOnKeyLog(Self,aLabel,FClientRandom,aSecret);
end;


procedure TTLSServerConnection.SendServerFlight(const aClientShare: TBytes);

var
  lRandom, lServerShare, lShared, lZeros, lEmptyHash, lEarly, lDerived, lHandshakeSecret, lServerHandshake: TBytes;
  lMaster, lServerApp, lFlightHash, lVerify, lFinished: TBytes;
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
  try
    lShared:=ComputeSharedSecret(aClientShare,lServerShare);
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
    FWriteCipher.SetSecret(FSuite,lServerHandshake);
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
    Wipe(lDerived);
    lDerived:=TTLS.DeriveSecret(FHash,lHandshakeSecret,'derived',lEmptyHash);
    lMaster:=TTLS.HkdfExtract(FHash,lDerived,lZeros);
    FClientAppSecret:=TTLS.DeriveSecret(FHash,lMaster,'c ap traffic',lFlightHash);
    lServerApp:=TTLS.DeriveSecret(FHash,lMaster,'s ap traffic',lFlightHash);
    KeyLog('CLIENT_TRAFFIC_SECRET_0',FClientAppSecret);
    KeyLog('SERVER_TRAFFIC_SECRET_0',lServerApp);
    FExpectedFinished:=TTLS.FinishedVerifyData(FHash,FClientHandshakeSecret,lFlightHash);
    FWriteCipher.SetSecret(FSuite,lServerApp);
    FReadCipher.SetSecret(FSuite,FClientHandshakeSecret);
    FStage:=tssWaitFinished;
  finally
    Wipe(lShared);
    Wipe(lEarly);
    Wipe(lDerived);
    Wipe(lHandshakeSecret);
    Wipe(lServerHandshake);
    Wipe(lMaster);
    Wipe(lServerApp);
  end;
end;


procedure TTLSServerConnection.ProcessFinished(const aMessage: TBytes);

begin
  if Length(aMessage)-4<>Length(FExpectedFinished) then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrFinishedLength,[Length(aMessage)-4]);
  if not ConstantTimeEqual(@aMessage[4],@FExpectedFinished[0],Length(FExpectedFinished)) then
    raise ETLSError.CreateAlert(TLSAlertDecryptError,SErrFinished);
  FReadCipher.SetSecret(FSuite,FClientAppSecret);
  Wipe(FClientHandshakeSecret);
  Wipe(FClientAppSecret);
  Wipe(FExpectedFinished);
  FTranscript.Clear;
  FSkipEarlyData:=False;
  FStage:=tssDone;
  FState:=tcsConnected;
end;


procedure TTLSServerConnection.ProcessKeyUpdate(const aMessage: TBytes);

begin
  if Length(aMessage)<>5 then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrKeyUpdate,[Length(aMessage)-4]);
  if aMessage[4]>1 then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyUpdate,[aMessage[4]]);
  if not FHandshake.IsEmpty then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrKeyChangeBoundary);
  FReadCipher.UpdateSecret;
  if (aMessage[4]=1) and not FCloseSent then
    SendKeyUpdate(0);
end;


procedure TTLSServerConnection.SendKeyUpdate(aRequest: Byte);

var
  lMessage: array[0..4] of Byte;

begin
  lMessage[0]:=TLSHandshakeKeyUpdate;
  lMessage[1]:=0;
  lMessage[2]:=0;
  lMessage[3]:=1;
  lMessage[4]:=aRequest;
  FWriteCipher.Seal(TLSContentHandshake,@lMessage[0],SizeOf(lMessage),FOutput);
  FWriteCipher.UpdateSecret;
end;


procedure TTLSServerConnection.SendAlert(aLevel, aDescription: Byte);

var
  lAlert: array[0..1] of Byte;

begin
  lAlert[0]:=aLevel;
  lAlert[1]:=aDescription;
  if FWriteCipher.Active then
    FWriteCipher.Seal(TLSContentAlert,@lAlert[0],2,FOutput)
  else
    TLSWritePlainRecord(TLSContentAlert,@lAlert[0],2,FOutput);
end;


procedure TTLSServerConnection.Fail(aAlert: Byte; const aMessage: String);

begin
  if FState=tcsFailed then
    Exit;
  FErrorMessage:=aMessage;
  FAlertSent:=aAlert;
  FState:=tcsFailed;
  try
    SendAlert(TLSAlertLevelFatal,aAlert);
  except
    on E: Exception do
      ;
  end;
  FReadCipher.Clear;
  FWriteCipher.Clear;
  FHandshake.Clear;
  Wipe(FClientHandshakeSecret);
  Wipe(FClientAppSecret);
  Wipe(FExpectedFinished);
end;


function TTLSServerConnection.OutputPending: SizeInt;

begin
  Result:=FOutput.Count;
end;


function TTLSServerConnection.ReadOutput(aBuffer: PByte; aLen: SizeInt): SizeInt;

begin
  Result:=FOutput.Read(aBuffer,aLen);
end;


function TTLSServerConnection.TakeOutput: TBytes;

begin
  Result:=FOutput.TakeAll;
end;


function TTLSServerConnection.ApplicationDataAvailable: SizeInt;

begin
  Result:=FAppData.Count;
end;


function TTLSServerConnection.ReadApplicationData(aBuffer: PByte; aLen: SizeInt): SizeInt;

begin
  Result:=FAppData.Read(aBuffer,aLen);
end;


procedure TTLSServerConnection.WriteApplicationData(aData: PByte; aLen: SizeInt);

var
  lCount: SizeInt;

begin
  if (FStage<>tssDone) or (FState=tcsFailed) or FCloseSent then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNotConnected);
  while aLen>0 do
    begin
    lCount:=aLen;
    if lCount>TLSMaxPlaintext then
      lCount:=TLSMaxPlaintext;
    if FWriteCipher.Sequence>=FKeyUpdateLimit then
      SendKeyUpdate(0);
    FWriteCipher.Seal(TLSContentApplicationData,aData,lCount,FOutput);
    Inc(aData,lCount);
    Dec(aLen,lCount);
    end;
end;


procedure TTLSServerConnection.WriteApplicationData(const aData: TBytes);

begin
  WriteApplicationData(PByte(aData),Length(aData));
end;


procedure TTLSServerConnection.UpdateKeys(aRequestPeer: Boolean);

begin
  if (FStage<>tssDone) or (FState=tcsFailed) or FCloseSent then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNotConnected);
  SendKeyUpdate(Ord(aRequestPeer));
end;


procedure TTLSServerConnection.Close;

begin
  if FCloseSent or (FState=tcsFailed) then
    Exit;
  SendAlert(TLSAlertLevelWarning,TLSAlertCloseNotify);
  FCloseSent:=True;
  FState:=tcsClosed;
end;


end.
