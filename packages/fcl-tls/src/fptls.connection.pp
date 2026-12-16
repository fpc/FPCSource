{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Transport-independent TLS 1.3 connection (RFC 8446): records, alerts, KeyUpdate and application data.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Connection;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Utils, System.Hash.Tls.Kdf, FpTls.Consts, FpTls.Types, FpTls.Buffers,
  FpTls.RecordLayer;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fphashutils, fptlskdf, FpTls.Consts, FpTls.Types, FpTls.Buffers, FpTls.RecordLayer;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Records written with one key before a KeyUpdate is sent.
  TLSDefaultKeyUpdateLimit = QWord(1) shl 24;

type
  // Encryption level of handshake data in QUIC mode (RFC 9001 section 4.1.3).
  TTLSQuicLevel = (tqlInitial, tqlHandshake, tqlApplication);

  // Kind of a QUIC mode output item: handshake data to send, or a new read or write traffic secret.
  TTLSQuicItemKind = (tqiData, tqiReadSecret, tqiWriteSecret);

  // Output of a connection in QUIC mode: handshake data or a traffic secret for Level.
  TTLSQuicItem = record
    Kind: TTLSQuicItemKind;
    Level: TTLSQuicLevel;
    Data: TBytes;
  end;

  // One endpoint of a TLS 1.3 connection. Received bytes go in through Feed; bytes to send come out of ReadOutput.
  // In QUIC mode handshake data goes in through FeedHandshake and output comes out of TakeQuicItem.
  TTLSConnection = class
  private
    FQuicItems: array of TTLSQuicItem;
    FQuicFirst: Integer;
    FQuicReadLevel: TTLSQuicLevel;
    FQuicWriteLevel: TTLSQuicLevel;
    FState: TTLSConnectionState;
    FInput: TTLSByteQueue;
    FAppData: TTLSByteQueue;
    FHandshake: TTLSHandshakeAssembler;
    FHandshakeDone: Boolean;
    FCCSReceived: Boolean;
    FPeerClosed: Boolean;
    FCloseSent: Boolean;
    FAlertSent: Integer;
    FPeerAlert: Integer;
    FErrorMessage: String;
    FKeyUpdateLimit: QWord;
    FOnKeyLog: TTLSKeyLogEvent;
    procedure ProcessRecord(const aHeader: TTLSRecordHeader; const aBody: TBytes);
    procedure ProcessContent(aType: Byte; const aContent: TBytes);
    procedure ProcessChangeCipherSpec(const aBody: TBytes);
    procedure ProcessAlert(const aContent: TBytes);
    procedure ProcessKeyUpdate(const aMessage: TBytes);
    procedure SendKeyUpdate(aRequest: Byte);
    procedure AddQuicItem(aKind: TTLSQuicItemKind; aLevel: TTLSQuicLevel; const aData: TBytes);
  protected
    FOutput: TTLSByteQueue;
    FReadCipher: TTLSRecordCipher;
    FWriteCipher: TTLSRecordCipher;
    FTranscript: TTLSTranscriptHash;
    FClientRandom: TBytes;
    FSuite: TTLSCipherSuite;
    FHash: TTLSHashAlgorithm;
    FGroup: TTLSGroup;
    FScheme: Word;
    FServerName: String;
    FALPNProtocol: String;
    FQuic: Boolean;
    FQuicParams: TBytes;
    FPeerQuicParams: TBytes;
    FHasPeerQuicParams: Boolean;
    // Install aSecret for reading: the record cipher, or in QUIC mode the next read level.
    procedure SetReadSecret(const aSecret: TBytes);
    // Install aSecret for writing: the record cipher, or in QUIC mode the next write level.
    procedure SetWriteSecret(const aSecret: TBytes);
    // Keep the transport parameters received from the peer.
    procedure SetPeerQuicParams(const aParams: TBytes);
    // Process a handshake message received before the handshake finished.
    procedure ProcessHandshakeMessage(const aMessage: TBytes); virtual; abstract;
    // Process a handshake message received after the handshake finished: KeyUpdate, others are unexpected.
    procedure ProcessPostHandshakeMessage(const aMessage: TBytes); virtual;
    // True when a change_cipher_spec record may arrive now.
    function ChangeCipherSpecAllowed: Boolean; virtual; abstract;
    // True when an application_data record of aLen bytes that cannot be decrypted is skipped.
    function SkipRecord(aLen: Integer): Boolean; virtual;
    // Called after a protected record decrypted.
    procedure RecordDecrypted; virtual;
    // Wipe the handshake secrets kept by the descendant.
    procedure WipeSecrets; virtual;
    // ETLSError (unexpected_message) when a partial handshake message is buffered at a key change.
    procedure CheckKeyChangeBoundary;
    // Queue handshake data in records, protected when a write key is set.
    procedure SendHandshakeData(const aData: TBytes);
    // Queue an alert, protected when a write key is set.
    procedure SendAlert(aLevel, aDescription: Byte);
    // Report a traffic secret to OnKeyLog.
    procedure KeyLog(const aLabel: String; const aSecret: TBytes);
    // Mark the handshake as finished and the connection as established.
    procedure HandshakeFinished;
    // Queue a fatal alert aAlert, set State to tcsFailed and wipe the keys.
    procedure Fail(aAlert: Byte; const aMessage: String);
    // Fill aCount bytes at aBuffer with random bytes.
    procedure GetRandom(aBuffer: PByte; aCount: Integer); virtual;
    // True once the handshake finished.
    property HandshakeDone: Boolean read FHandshakeDone;
  public
    // Connection without keys.
    constructor Create;
    // Wipe secrets and release the connection.
    destructor Destroy; override;
    // Process aLen bytes received from the peer. A protocol error queues an alert and sets State to tcsFailed.
    procedure Feed(aData: PByte; aLen: SizeInt); overload;
    // Process bytes received from the peer.
    procedure Feed(const aData: TBytes); overload;
    // Switch to QUIC mode (RFC 9001) with the encoded local transport parameters aParams; call before the
    // handshake starts. Handshake messages then travel without records, with no change_cipher_spec, no
    // KeyUpdate and no alert records.
    procedure EnableQuic(const aParams: TBytes);
    // QUIC mode: process aLen bytes of CRYPTO data received at aLevel. A protocol error sets State to tcsFailed
    // and AlertSent to the alert.
    procedure FeedHandshake(aLevel: TTLSQuicLevel; aData: PByte; aLen: SizeInt); overload;
    // QUIC mode: process CRYPTO data received at aLevel.
    procedure FeedHandshake(aLevel: TTLSQuicLevel; const aData: TBytes); overload;
    // QUIC mode: remove the oldest output item into aItem; False when there is none.
    function TakeQuicItem(out aItem: TTLSQuicItem): Boolean;
    // Number of bytes waiting to be sent to the peer.
    function OutputPending: SizeInt;
    // Move up to aLen bytes to send to the peer into aBuffer; returns the number moved.
    function ReadOutput(aBuffer: PByte; aLen: SizeInt): SizeInt;
    // Remove and return all bytes waiting to be sent.
    function TakeOutput: TBytes;
    // Number of decrypted application data bytes waiting to be read.
    function ApplicationDataAvailable: SizeInt;
    // Move up to aLen decrypted application data bytes into aBuffer; returns the number moved.
    function ReadApplicationData(aBuffer: PByte; aLen: SizeInt): SizeInt;
    // Encrypt aLen bytes of application data for the peer. ETLSError when the connection is not established
    // or in QUIC mode.
    procedure WriteApplicationData(aData: PByte; aLen: SizeInt); overload;
    // Encrypt application data for the peer. ETLSError when the connection is not established.
    procedure WriteApplicationData(const aData: TBytes); overload;
    // Queue a KeyUpdate and switch to the next write key; with aRequestPeer the peer is asked to update its
    // write key too. ETLSError when the connection is not established or in QUIC mode.
    procedure UpdateKeys(aRequestPeer: Boolean = False);
    // Queue a close_notify alert; no application data can be written afterwards. Does nothing in QUIC mode.
    procedure Close;
    // Connection state.
    property State: TTLSConnectionState read FState;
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
    // Signature scheme of the server CertificateVerify.
    property SignatureScheme: Word read FScheme;
    // Host name of the server_name extension, empty when none.
    property ServerName: String read FServerName;
    // Negotiated application protocol, empty when none.
    property ALPNProtocol: String read FALPNProtocol;
    // Records written with one key before a KeyUpdate is sent.
    property KeyUpdateLimit: QWord read FKeyUpdateLimit write FKeyUpdateLimit;
    // Called with each traffic secret.
    property OnKeyLog: TTLSKeyLogEvent read FOnKeyLog write FOnKeyLog;
    // True in QUIC mode.
    property QuicMode: Boolean read FQuic;
    // QUIC mode: True once the transport parameters of the peer were received.
    property HasPeerTransportParameters: Boolean read FHasPeerQuicParams;
    // QUIC mode: encoded transport parameters of the peer.
    property PeerTransportParameters: TBytes read FPeerQuicParams;
  end;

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
  SErrPeerClosed = 'Connection closed by the peer during the handshake';
  SErrKeyUpdate = 'Invalid KeyUpdate request %d';
  SErrNotConnected = 'Connection is not established';
  SErrQuicMode = 'Not available in QUIC mode';
  SErrNotQuic = 'Connection is not in QUIC mode';
  SErrQuicStarted = 'QUIC mode enabled after the handshake started';
  SErrQuicLevel = 'Handshake data at encryption level %d, expected level %d';


{ TTLSConnection }

constructor TTLSConnection.Create;

begin
  inherited Create;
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


destructor TTLSConnection.Destroy;

var
  I: Integer;

begin
  for I:=FQuicFirst to Length(FQuicItems)-1 do
    if FQuicItems[I].Kind<>tqiData then
      TLSWipe(FQuicItems[I].Data);
  WipeSecrets;
  FTranscript.Clear;
  FreeAndNil(FReadCipher);
  FreeAndNil(FWriteCipher);
  FreeAndNil(FHandshake);
  FreeAndNil(FAppData);
  FreeAndNil(FOutput);
  FreeAndNil(FInput);
  inherited Destroy;
end;


procedure TTLSConnection.GetRandom(aBuffer: PByte; aCount: Integer);

begin
  SecureRandomBytes(aBuffer,aCount);
end;


procedure TTLSConnection.WipeSecrets;

begin
end;


function TTLSConnection.SkipRecord(aLen: Integer): Boolean;

begin
  Result:=False;
end;


procedure TTLSConnection.RecordDecrypted;

begin
end;


procedure TTLSConnection.Feed(aData: PByte; aLen: SizeInt);

var
  lHeader: TTLSRecordHeader;
  lBody: TBytes;

begin
  if (FState=tcsFailed) or FPeerClosed then
    Exit;
  if FQuic then
    begin
    Fail(TLSAlertInternalError,SErrQuicMode);
    Exit;
    end;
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


procedure TTLSConnection.Feed(const aData: TBytes);

begin
  Feed(PByte(aData),Length(aData));
end;


procedure TTLSConnection.EnableQuic(const aParams: TBytes);

begin
  if (Length(FClientRandom)>0) or (FOutput.Count>0) then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrQuicStarted);
  FQuic:=True;
  FQuicParams:=Copy(aParams);
end;


procedure TTLSConnection.FeedHandshake(aLevel: TTLSQuicLevel; aData: PByte; aLen: SizeInt);

var
  lContent: TBytes;

begin
  if (FState=tcsFailed) or (aLen<=0) then
    Exit;
  try
    if not FQuic then
      raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNotQuic);
    if aLevel<>FQuicReadLevel then
      raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrQuicLevel,[Ord(aLevel),Ord(FQuicReadLevel)]);
    lContent:=nil;
    SetLength(lContent,aLen);
    Move(aData^,lContent[0],aLen);
    ProcessContent(TLSContentHandshake,lContent);
  except
    on E: ETLSError do
      Fail(E.Alert,E.Message);
    on E: Exception do
      Fail(TLSAlertInternalError,E.Message);
  end;
end;


procedure TTLSConnection.FeedHandshake(aLevel: TTLSQuicLevel; const aData: TBytes);

begin
  FeedHandshake(aLevel,PByte(aData),Length(aData));
end;


procedure TTLSConnection.AddQuicItem(aKind: TTLSQuicItemKind; aLevel: TTLSQuicLevel; const aData: TBytes);

var
  lCount: Integer;

begin
  lCount:=Length(FQuicItems);
  SetLength(FQuicItems,lCount+1);
  FQuicItems[lCount].Kind:=aKind;
  FQuicItems[lCount].Level:=aLevel;
  FQuicItems[lCount].Data:=Copy(aData);
end;


function TTLSConnection.TakeQuicItem(out aItem: TTLSQuicItem): Boolean;

begin
  aItem:=Default(TTLSQuicItem);
  Result:=FQuicFirst<Length(FQuicItems);
  if not Result then
    Exit;
  aItem:=FQuicItems[FQuicFirst];
  FQuicItems[FQuicFirst].Data:=nil;
  Inc(FQuicFirst);
  if FQuicFirst=Length(FQuicItems) then
    begin
    FQuicItems:=nil;
    FQuicFirst:=0;
    end;
end;


procedure TTLSConnection.SetReadSecret(const aSecret: TBytes);

begin
  if not FQuic then
    begin
    FReadCipher.SetSecret(FSuite,aSecret);
    Exit;
    end;
  if FQuicReadLevel<High(TTLSQuicLevel) then
    Inc(FQuicReadLevel);
  AddQuicItem(tqiReadSecret,FQuicReadLevel,aSecret);
end;


procedure TTLSConnection.SetWriteSecret(const aSecret: TBytes);

begin
  if not FQuic then
    begin
    FWriteCipher.SetSecret(FSuite,aSecret);
    Exit;
    end;
  if FQuicWriteLevel<High(TTLSQuicLevel) then
    Inc(FQuicWriteLevel);
  AddQuicItem(tqiWriteSecret,FQuicWriteLevel,aSecret);
end;


procedure TTLSConnection.SetPeerQuicParams(const aParams: TBytes);

begin
  FPeerQuicParams:=Copy(aParams);
  FHasPeerQuicParams:=True;
end;


procedure TTLSConnection.ProcessRecord(const aHeader: TTLSRecordHeader; const aBody: TBytes);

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
          if SkipRecord(Length(aBody)) then
            Exit;
          raise ETLSError.CreateAlert(TLSAlertBadRecordMac,SErrBadRecordMac);
          end;
        RecordDecrypted;
        ProcessContent(lType,lContent);
        end
      else if not SkipRecord(Length(aBody)) then
        raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aHeader[0]]);
    TLSContentAlert:
      if FReadCipher.Active and FHandshakeDone then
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


procedure TTLSConnection.ProcessChangeCipherSpec(const aBody: TBytes);

begin
  if (Length(aBody)<>1) or (aBody[0]<>1) or FCCSReceived or not ChangeCipherSpecAllowed or not FHandshake.IsEmpty then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrBadCCS);
  FCCSReceived:=True;
end;


procedure TTLSConnection.ProcessContent(aType: Byte; const aContent: TBytes);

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
        if FHandshakeDone then
          ProcessPostHandshakeMessage(lMessage)
        else
          ProcessHandshakeMessage(lMessage);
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
      if not FHandshakeDone then
        raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrAppDataEarly);
      FAppData.Append(aContent);
      end;
  else
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedRecord,[aType]);
  end;
end;


procedure TTLSConnection.ProcessAlert(const aContent: TBytes);

begin
  if Length(aContent)<>2 then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrAlertLength,[Length(aContent)]);
  case aContent[1] of
    TLSAlertCloseNotify:
      begin
      FPeerClosed:=True;
      if not FHandshakeDone then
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


procedure TTLSConnection.ProcessPostHandshakeMessage(const aMessage: TBytes);

begin
  if (aMessage[0]<>TLSHandshakeKeyUpdate) or FQuic then
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrUnexpectedMessage,[aMessage[0]]);
  ProcessKeyUpdate(aMessage);
end;


procedure TTLSConnection.ProcessKeyUpdate(const aMessage: TBytes);

begin
  if Length(aMessage)<>5 then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrKeyUpdate,[Length(aMessage)-4]);
  if aMessage[4]>1 then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyUpdate,[aMessage[4]]);
  CheckKeyChangeBoundary;
  FReadCipher.UpdateSecret;
  if (aMessage[4]=1) and not FCloseSent then
    SendKeyUpdate(0);
end;


procedure TTLSConnection.CheckKeyChangeBoundary;

begin
  if not FHandshake.IsEmpty then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrKeyChangeBoundary);
end;


procedure TTLSConnection.SendHandshakeData(const aData: TBytes);

var
  lPos, lCount: SizeInt;

begin
  if FQuic then
    begin
    AddQuicItem(tqiData,FQuicWriteLevel,aData);
    Exit;
    end;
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


procedure TTLSConnection.KeyLog(const aLabel: String; const aSecret: TBytes);

begin
  if Assigned(FOnKeyLog) then
    FOnKeyLog(Self,aLabel,FClientRandom,aSecret);
end;


procedure TTLSConnection.HandshakeFinished;

begin
  FTranscript.Clear;
  FHandshakeDone:=True;
  FState:=tcsConnected;
end;


procedure TTLSConnection.SendKeyUpdate(aRequest: Byte);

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


procedure TTLSConnection.SendAlert(aLevel, aDescription: Byte);

var
  lAlert: array[0..1] of Byte;

begin
  if FQuic then
    Exit;
  lAlert[0]:=aLevel;
  lAlert[1]:=aDescription;
  if FWriteCipher.Active then
    FWriteCipher.Seal(TLSContentAlert,@lAlert[0],2,FOutput)
  else
    TLSWritePlainRecord(TLSContentAlert,@lAlert[0],2,FOutput);
end;


procedure TTLSConnection.Fail(aAlert: Byte; const aMessage: String);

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
  FTranscript.Clear;
  WipeSecrets;
end;


function TTLSConnection.OutputPending: SizeInt;

begin
  Result:=FOutput.Count;
end;


function TTLSConnection.ReadOutput(aBuffer: PByte; aLen: SizeInt): SizeInt;

begin
  Result:=FOutput.Read(aBuffer,aLen);
end;


function TTLSConnection.TakeOutput: TBytes;

begin
  Result:=FOutput.TakeAll;
end;


function TTLSConnection.ApplicationDataAvailable: SizeInt;

begin
  Result:=FAppData.Count;
end;


function TTLSConnection.ReadApplicationData(aBuffer: PByte; aLen: SizeInt): SizeInt;

begin
  Result:=FAppData.Read(aBuffer,aLen);
end;


procedure TTLSConnection.WriteApplicationData(aData: PByte; aLen: SizeInt);

var
  lCount: SizeInt;

begin
  if FQuic then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrQuicMode);
  if not FHandshakeDone or (FState=tcsFailed) or FCloseSent then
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


procedure TTLSConnection.WriteApplicationData(const aData: TBytes);

begin
  WriteApplicationData(PByte(aData),Length(aData));
end;


procedure TTLSConnection.UpdateKeys(aRequestPeer: Boolean);

begin
  if FQuic then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrQuicMode);
  if not FHandshakeDone or (FState=tcsFailed) or FCloseSent then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNotConnected);
  SendKeyUpdate(Ord(aRequestPeer));
end;


procedure TTLSConnection.Close;

begin
  if FCloseSent or (FState=tcsFailed) or FQuic then
    Exit;
  SendAlert(TLSAlertLevelWarning,TLSAlertCloseNotify);
  FCloseSent:=True;
  FState:=tcsClosed;
end;


end.
