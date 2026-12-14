{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 (RFC 8446) cipher suite, group and signature scheme types and the protocol error.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Types;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Tls.Kdf, FpTls.Consts;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fptlskdf, FpTls.Consts;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Cipher suites of this implementation.
  TTLSCipherSuite = (tcsAES128GCMSHA256, tcsAES256GCMSHA384, tcsChaCha20Poly1305SHA256);
  TTLSCipherSuites = array of TTLSCipherSuite;

  // Key exchange groups of this implementation.
  TTLSGroup = (tgX25519, tgSecp256r1, tgSecp384r1);
  TTLSGroups = array of TTLSGroup;

  TTLSSignatureSchemes = array of Word;
  TTLSWordArray = array of Word;
  // DER certificates, the end-entity certificate first.
  TTLSCertificateChain = array of TBytes;

  // Connection state: handshake running, established, closed by a close_notify, or failed.
  TTLSConnectionState = (tcsHandshake, tcsConnected, tcsClosed, tcsFailed);

  // Called for every new traffic secret; aLabel is the NSS key log label.
  TTLSKeyLogEvent = procedure(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes) of object;

  // Protocol error; Alert is the alert description sent to the peer.
  ETLSError = class(Exception)
  private
    FAlert: Byte;
  public
    // Error with alert description aAlert.
    constructor CreateAlert(aAlert: Byte; const aMsg: String);
    // Error with alert description aAlert and a formatted message.
    constructor CreateAlertFmt(aAlert: Byte; const aFmt: String; const aArgs: array of const);
    // Alert description sent to the peer.
    property Alert: Byte read FAlert;
  end;

// Wire code point of aSuite.
function TLSCipherSuiteCode(aSuite: TTLSCipherSuite): Word;
// Hash function of aSuite.
function TLSCipherSuiteHash(aSuite: TTLSCipherSuite): TTLSHashAlgorithm;
// AEAD key length in bytes of aSuite.
function TLSCipherSuiteKeyLength(aSuite: TTLSCipherSuite): Integer;
// Wire code point of aGroup.
function TLSGroupCode(aGroup: TTLSGroup): Word;
// Name of alert description aAlert.
function TLSAlertName(aAlert: Byte): String;
// Zero and release aBytes.
procedure TLSWipe(var aBytes: TBytes);
// True when aList contains aValue.
function TLSContainsWord(const aList: array of Word; aValue: Word): Boolean;
// True when aA and aB hold the same bytes.
function TLSSameBytes(const aA, aB: TBytes): Boolean;

implementation

const
  SuiteCodes: array[TTLSCipherSuite] of Word = (TLS_AES_128_GCM_SHA256, TLS_AES_256_GCM_SHA384,
    TLS_CHACHA20_POLY1305_SHA256);
  SuiteHashes: array[TTLSCipherSuite] of TTLSHashAlgorithm = (thaSHA256, thaSHA384, thaSHA256);
  SuiteKeyLengths: array[TTLSCipherSuite] of Integer = (16, 32, 32);
  GroupCodes: array[TTLSGroup] of Word = (TLSGroupX25519, TLSGroupSecp256r1, TLSGroupSecp384r1);


function TLSCipherSuiteCode(aSuite: TTLSCipherSuite): Word;

begin
  Result:=SuiteCodes[aSuite];
end;


function TLSCipherSuiteHash(aSuite: TTLSCipherSuite): TTLSHashAlgorithm;

begin
  Result:=SuiteHashes[aSuite];
end;


function TLSCipherSuiteKeyLength(aSuite: TTLSCipherSuite): Integer;

begin
  Result:=SuiteKeyLengths[aSuite];
end;


function TLSGroupCode(aGroup: TTLSGroup): Word;

begin
  Result:=GroupCodes[aGroup];
end;


function TLSAlertName(aAlert: Byte): String;

begin
  case aAlert of
    TLSAlertCloseNotify: Result:='close_notify';
    TLSAlertUnexpectedMessage: Result:='unexpected_message';
    TLSAlertBadRecordMac: Result:='bad_record_mac';
    TLSAlertRecordOverflow: Result:='record_overflow';
    TLSAlertHandshakeFailure: Result:='handshake_failure';
    TLSAlertBadCertificate: Result:='bad_certificate';
    TLSAlertIllegalParameter: Result:='illegal_parameter';
    TLSAlertDecodeError: Result:='decode_error';
    TLSAlertDecryptError: Result:='decrypt_error';
    TLSAlertProtocolVersion: Result:='protocol_version';
    TLSAlertInsufficientSecurity: Result:='insufficient_security';
    TLSAlertInternalError: Result:='internal_error';
    TLSAlertUserCanceled: Result:='user_canceled';
    TLSAlertMissingExtension: Result:='missing_extension';
    TLSAlertUnsupportedExtension: Result:='unsupported_extension';
    TLSAlertUnrecognizedName: Result:='unrecognized_name';
    TLSAlertNoApplicationProtocol: Result:='no_application_protocol';
    TLSAlertUnsupportedCertificate: Result:='unsupported_certificate';
    TLSAlertCertificateRevoked: Result:='certificate_revoked';
    TLSAlertCertificateExpired: Result:='certificate_expired';
    TLSAlertCertificateUnknown: Result:='certificate_unknown';
    TLSAlertUnknownCA: Result:='unknown_ca';
    TLSAlertAccessDenied: Result:='access_denied';
    TLSAlertCertificateRequired: Result:='certificate_required';
  else
    Result:='alert '+IntToStr(aAlert);
  end;
end;


procedure TLSWipe(var aBytes: TBytes);

begin
  if Length(aBytes)>0 then
    FillChar(aBytes[0],Length(aBytes),0);
  aBytes:=nil;
end;


function TLSContainsWord(const aList: array of Word; aValue: Word): Boolean;

var
  I: Integer;

begin
  Result:=False;
  for I:=0 to High(aList) do
    if aList[I]=aValue then
      Exit(True);
end;


function TLSSameBytes(const aA, aB: TBytes): Boolean;

begin
  Result:=(Length(aA)=Length(aB)) and ((Length(aA)=0) or CompareMem(@aA[0],@aB[0],Length(aA)));
end;


{ ETLSError }

constructor ETLSError.CreateAlert(aAlert: Byte; const aMsg: String);

begin
  inherited Create(aMsg);
  FAlert:=aAlert;
end;


constructor ETLSError.CreateAlertFmt(aAlert: Byte; const aFmt: String; const aArgs: array of const);

begin
  inherited CreateFmt(aFmt,aArgs);
  FAlert:=aAlert;
end;


end.
