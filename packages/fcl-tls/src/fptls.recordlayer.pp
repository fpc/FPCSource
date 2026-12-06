{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 record layer (RFC 8446 section 5): record framing, record protection, handshake reassembly.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.RecordLayer;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Aes.Gcm, System.Hash.ChaCha20Poly1305, System.Hash.Tls.Kdf, FpTls.Consts, FpTls.Types,
  FpTls.Buffers;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fpaesgcm, fpchacha20poly1305, fptlskdf, FpTls.Consts, FpTls.Types, FpTls.Buffers;
{$ENDIF FPC_DOTTEDUNITS}

type
  TTLSNonce = array[0..TLSAeadNonceSize-1] of Byte;
  TTLSRecordHeader = array[0..TLSRecordHeaderSize-1] of Byte;

  // AEAD of a TLS 1.3 cipher suite bound to one key.
  TTLSAead = record
  private
    FSuite: TTLSCipherSuite;
    FGCM: TAESGCM;
    FChaCha: TChaCha20Poly1305;
  public
    // Set the key aKey for the AEAD of aSuite.
    procedure Init(aSuite: TTLSCipherSuite; const aKey: TBytes);
    // Encrypt aDataLen bytes at aData into aOut followed by the tag; aOut may be aData.
    procedure Seal(const aNonce: TTLSNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer; aOut: PByte);
    // Decrypt aDataLen bytes (ciphertext and tag) into aOut; False when authentication fails.
    function Open(const aNonce: TTLSNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
      aOut: PByte): Boolean;
    // Wipe the key.
    procedure Clear;
  end;

  // Protection of one direction of a connection with one traffic secret.
  TTLSRecordCipher = class
  private
    FAead: TTLSAead;
    FIV: TTLSNonce;
    FSequence: QWord;
    FActive: Boolean;
    FSuite: TTLSCipherSuite;
    FSecret: TBytes;
    procedure NextNonce(out aNonce: TTLSNonce);
  public
    // Wipe the key and secret and release the object.
    destructor Destroy; override;
    // Derive the key and IV of aSuite from traffic secret aSecret and reset the sequence number.
    procedure SetSecret(aSuite: TTLSCipherSuite; const aSecret: TBytes);
    // Replace the traffic secret with the next one (RFC 8446 section 7.2).
    procedure UpdateSecret;
    // Wipe the key and secret; records are no longer protected.
    procedure Clear;
    // Append the protected record for aLen bytes (at most TLSMaxPlaintext) of content type aType to aOut.
    procedure Seal(aType: Byte; aData: PByte; aLen: Integer; aOut: TTLSByteQueue);
    // Decrypt the record with header aHeader and aLen body bytes at aBody. False when authentication fails.
    // Otherwise aType is the inner content type and aContent the content without padding.
    // ETLSError for an inner plaintext over the size limit or without a content type.
    function Open(const aHeader: TTLSRecordHeader; aBody: PByte; aLen: Integer; out aType: Byte;
      out aContent: TBytes): Boolean;
    // True once a secret is set.
    property Active: Boolean read FActive;
    // Sequence number of the next record.
    property Sequence: QWord read FSequence;
    // Cipher suite of the current secret.
    property Suite: TTLSCipherSuite read FSuite;
    // Current traffic secret.
    property Secret: TBytes read FSecret;
  end;

  // Reassembly of handshake messages from handshake record contents.
  TTLSHandshakeAssembler = class
  private
    FBuffer: TTLSByteQueue;
  public
    // Empty assembler.
    constructor Create;
    // Wipe buffered data and release the object.
    destructor Destroy; override;
    // Add aLen bytes of handshake record content.
    procedure Append(aData: PByte; aLen: Integer);
    // Next complete message including its 4-byte header; False when none is complete.
    // ETLSError when a message is longer than TLSMaxHandshakeMessage.
    function NextMessage(out aMessage: TBytes): Boolean;
    // True when no partial message is buffered.
    function IsEmpty: Boolean;
    // Discard buffered data.
    procedure Clear;
  end;

// Remove the next complete record from aInput; False when it is incomplete.
// ETLSError (unexpected_message) for an unknown content type, (record_overflow) for a length above TLSMaxCiphertext,
// or above TLSMaxPlaintext for a record type other than application_data.
function TLSNextRecord(aInput: TTLSByteQueue; out aHeader: TTLSRecordHeader; out aBody: TBytes): Boolean;
// Append an unprotected record for aLen bytes (at most TLSMaxPlaintext) of content type aType to aOut.
procedure TLSWritePlainRecord(aType: Byte; aData: PByte; aLen: Integer; aOut: TTLSByteQueue);

implementation

resourcestring
  SErrRecordOverflow = 'Record of %d bytes exceeds the limit of %d bytes';
  SErrNoContentType = 'Protected record without content type';
  SErrSequenceExhausted = 'Record sequence number exhausted';
  SErrRecordTooLong = 'Record content of %d bytes exceeds %d bytes';
  SErrHandshakeTooLong = 'Handshake message of %d bytes exceeds %d bytes';
  SErrNoSecret = 'Record protection without key';
  SErrContentType = 'Unknown record content type %d';


function TLSNextRecord(aInput: TTLSByteQueue; out aHeader: TTLSRecordHeader; out aBody: TBytes): Boolean;

var
  lData: PByte;
  lLen: Integer;

begin
  aBody:=nil;
  aHeader:=Default(TTLSRecordHeader);
  Result:=False;
  if aInput.Count<TLSRecordHeaderSize then
    Exit;
  lData:=aInput.Peek;
  if (lData[0]<TLSContentChangeCipherSpec) or (lData[0]>TLSContentApplicationData) then
    raise ETLSError.CreateAlertFmt(TLSAlertUnexpectedMessage,SErrContentType,[lData[0]]);
  lLen:=(Integer(lData[3]) shl 8) or lData[4];
  if lLen>TLSMaxCiphertext then
    raise ETLSError.CreateAlertFmt(TLSAlertRecordOverflow,SErrRecordOverflow,[lLen,TLSMaxCiphertext]);
  // Only application_data records are protected.
  if (lData[0]<>TLSContentApplicationData) and (lLen>TLSMaxPlaintext) then
    raise ETLSError.CreateAlertFmt(TLSAlertRecordOverflow,SErrRecordOverflow,[lLen,TLSMaxPlaintext]);
  if aInput.Count<TLSRecordHeaderSize+lLen then
    Exit;
  Move(lData^,aHeader[0],TLSRecordHeaderSize);
  SetLength(aBody,lLen);
  if lLen>0 then
    Move(lData[TLSRecordHeaderSize],aBody[0],lLen);
  aInput.Consume(TLSRecordHeaderSize+lLen);
  Result:=True;
end;


procedure TLSWritePlainRecord(aType: Byte; aData: PByte; aLen: Integer; aOut: TTLSByteQueue);

var
  lHeader: TTLSRecordHeader;

begin
  if aLen>TLSMaxPlaintext then
    raise ETLSError.CreateAlertFmt(TLSAlertInternalError,SErrRecordTooLong,[aLen,TLSMaxPlaintext]);
  lHeader[0]:=aType;
  lHeader[1]:=Hi(TLSVersion12);
  lHeader[2]:=Lo(TLSVersion12);
  lHeader[3]:=Byte(aLen shr 8);
  lHeader[4]:=Byte(aLen);
  aOut.Append(@lHeader[0],TLSRecordHeaderSize);
  aOut.Append(aData,aLen);
end;


{ TTLSAead }

procedure TTLSAead.Init(aSuite: TTLSCipherSuite; const aKey: TBytes);

begin
  Clear;
  FSuite:=aSuite;
  if aSuite=tcsChaCha20Poly1305SHA256 then
    FChaCha.Init(aKey)
  else
    FGCM.Init(aKey);
end;


procedure TTLSAead.Seal(const aNonce: TTLSNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
  aOut: PByte);

begin
  if FSuite=tcsChaCha20Poly1305SHA256 then
    FChaCha.Seal(@aNonce[0],TLSAeadNonceSize,aAD,aADLen,aData,aDataLen,aOut)
  else
    FGCM.Seal(@aNonce[0],TLSAeadNonceSize,aAD,aADLen,aData,aDataLen,aOut);
end;


function TTLSAead.Open(const aNonce: TTLSNonce; aAD: PByte; aADLen: Integer; aData: PByte; aDataLen: Integer;
  aOut: PByte): Boolean;

begin
  if FSuite=tcsChaCha20Poly1305SHA256 then
    Result:=FChaCha.Open(@aNonce[0],TLSAeadNonceSize,aAD,aADLen,aData,aDataLen,aOut)
  else
    Result:=FGCM.Open(@aNonce[0],TLSAeadNonceSize,aAD,aADLen,aData,aDataLen,aOut);
end;


procedure TTLSAead.Clear;

begin
  FGCM.Clear;
  FChaCha.Clear;
end;


{ TTLSRecordCipher }

destructor TTLSRecordCipher.Destroy;

begin
  Clear;
  inherited Destroy;
end;


procedure TTLSRecordCipher.SetSecret(aSuite: TTLSCipherSuite; const aSecret: TBytes);

var
  lHash: TTLSHashAlgorithm;
  lKey, lIV: TBytes;

begin
  Clear;
  lHash:=TLSCipherSuiteHash(aSuite);
  lKey:=TTLS.HkdfExpandLabel(lHash,aSecret,'key',nil,TLSCipherSuiteKeyLength(aSuite));
  lIV:=TTLS.HkdfExpandLabel(lHash,aSecret,'iv',nil,TLSAeadNonceSize);
  try
    FAead.Init(aSuite,lKey);
    Move(lIV[0],FIV[0],TLSAeadNonceSize);
  finally
    FillChar(lKey[0],Length(lKey),0);
    FillChar(lIV[0],Length(lIV),0);
  end;
  FSuite:=aSuite;
  FSecret:=Copy(aSecret);
  FSequence:=0;
  FActive:=True;
end;


procedure TTLSRecordCipher.UpdateSecret;

var
  lNext: TBytes;

begin
  if not FActive then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoSecret);
  lNext:=TTLS.HkdfExpandLabel(TLSCipherSuiteHash(FSuite),FSecret,'traffic upd',nil,Length(FSecret));
  try
    SetSecret(FSuite,lNext);
  finally
    FillChar(lNext[0],Length(lNext),0);
  end;
end;


procedure TTLSRecordCipher.Clear;

begin
  FAead.Clear;
  FillChar(FIV,SizeOf(FIV),0);
  if Length(FSecret)>0 then
    FillChar(FSecret[0],Length(FSecret),0);
  FSecret:=nil;
  FSequence:=0;
  FActive:=False;
end;


procedure TTLSRecordCipher.NextNonce(out aNonce: TTLSNonce);

var
  I: Integer;
  lSeq: QWord;

begin
  if FSequence=High(QWord) then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrSequenceExhausted);
  aNonce:=FIV;
  lSeq:=FSequence;
  for I:=TLSAeadNonceSize-1 downto TLSAeadNonceSize-8 do
    begin
    aNonce[I]:=aNonce[I] xor Byte(lSeq);
    lSeq:=lSeq shr 8;
    end;
  Inc(FSequence);
end;


procedure TTLSRecordCipher.Seal(aType: Byte; aData: PByte; aLen: Integer; aOut: TTLSByteQueue);

var
  lRecord: TBytes;
  lNonce: TTLSNonce;
  lBodyLen: Integer;

begin
  if not FActive then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoSecret);
  if aLen>TLSMaxPlaintext then
    raise ETLSError.CreateAlertFmt(TLSAlertInternalError,SErrRecordTooLong,[aLen,TLSMaxPlaintext]);
  lBodyLen:=aLen+1+TLSAeadTagSize;
  lRecord:=nil;
  SetLength(lRecord,TLSRecordHeaderSize+lBodyLen);
  lRecord[0]:=TLSContentApplicationData;
  lRecord[1]:=Hi(TLSVersion12);
  lRecord[2]:=Lo(TLSVersion12);
  lRecord[3]:=Byte(lBodyLen shr 8);
  lRecord[4]:=Byte(lBodyLen);
  if aLen>0 then
    Move(aData^,lRecord[TLSRecordHeaderSize],aLen);
  lRecord[TLSRecordHeaderSize+aLen]:=aType;
  NextNonce(lNonce);
  FAead.Seal(lNonce,@lRecord[0],TLSRecordHeaderSize,@lRecord[TLSRecordHeaderSize],aLen+1,@lRecord[TLSRecordHeaderSize]);
  aOut.Append(lRecord);
end;


function TTLSRecordCipher.Open(const aHeader: TTLSRecordHeader; aBody: PByte; aLen: Integer; out aType: Byte;
  out aContent: TBytes): Boolean;

var
  lNonce: TTLSNonce;
  lPlain: TBytes;
  lLen, lEnd: Integer;
  lSaved: QWord;

begin
  aType:=0;
  aContent:=nil;
  Result:=False;
  if not FActive then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoSecret);
  if aLen<TLSAeadTagSize+1 then
    Exit;
  lSaved:=FSequence;
  NextNonce(lNonce);
  lPlain:=nil;
  SetLength(lPlain,aLen-TLSAeadTagSize);
  if not FAead.Open(lNonce,@aHeader[0],TLSRecordHeaderSize,aBody,aLen,@lPlain[0]) then
    begin
    FSequence:=lSaved;
    Exit;
    end;
  lLen:=Length(lPlain);
  if lLen>TLSMaxPlaintext+1 then
    raise ETLSError.CreateAlertFmt(TLSAlertRecordOverflow,SErrRecordOverflow,[lLen,TLSMaxPlaintext+1]);
  lEnd:=lLen-1;
  while (lEnd>=0) and (lPlain[lEnd]=0) do
    Dec(lEnd);
  if lEnd<0 then
    raise ETLSError.CreateAlert(TLSAlertUnexpectedMessage,SErrNoContentType);
  aType:=lPlain[lEnd];
  SetLength(lPlain,lEnd);
  aContent:=lPlain;
  Result:=True;
end;


{ TTLSHandshakeAssembler }

constructor TTLSHandshakeAssembler.Create;

begin
  inherited Create;
  FBuffer:=TTLSByteQueue.Create;
end;


destructor TTLSHandshakeAssembler.Destroy;

begin
  FreeAndNil(FBuffer);
  inherited Destroy;
end;


procedure TTLSHandshakeAssembler.Append(aData: PByte; aLen: Integer);

begin
  FBuffer.Append(aData,aLen);
end;


function TTLSHandshakeAssembler.NextMessage(out aMessage: TBytes): Boolean;

var
  lData: PByte;
  lLen: Integer;

begin
  aMessage:=nil;
  Result:=False;
  if FBuffer.Count<4 then
    Exit;
  lData:=FBuffer.Peek;
  lLen:=(Integer(lData[1]) shl 16) or (Integer(lData[2]) shl 8) or lData[3];
  if lLen>TLSMaxHandshakeMessage then
    raise ETLSError.CreateAlertFmt(TLSAlertDecodeError,SErrHandshakeTooLong,[lLen,TLSMaxHandshakeMessage]);
  if FBuffer.Count<4+lLen then
    Exit;
  SetLength(aMessage,4+lLen);
  FBuffer.Read(@aMessage[0],4+lLen);
  Result:=True;
end;


function TTLSHandshakeAssembler.IsEmpty: Boolean;

begin
  Result:=FBuffer.Count=0;
end;


procedure TTLSHandshakeAssembler.Clear;

begin
  FBuffer.Clear;
end;


end.
