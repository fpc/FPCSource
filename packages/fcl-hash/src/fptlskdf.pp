{
  This file is part of the Free Component Library.
  Copyright (c) 2023 by the Free Pascal team.

  TLS 1.3 key derivation: HKDF (RFC 5869), HKDF-Expand-Label and Derive-Secret (RFC 8446 section 7.1).

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fptlskdf;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Sha256, System.Hash.Sha512;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fpsha256, fpsha512;
{$ENDIF FPC_DOTTEDUNITS}

type
  ETLSKdf = class(Exception);

  // Hash function of a TLS 1.3 cipher suite.
  TTLSHashAlgorithm = (thaSHA256, thaSHA384);

  // Running hash over handshake messages.
  TTLSTranscriptHash = record
  private
    FAlgorithm: TTLSHashAlgorithm;
    FSHA256: TSHA256;
    FSHA384: TSHA384;
  public
    // Starts an empty transcript hashed with aAlgorithm.
    procedure Init(aAlgorithm: TTLSHashAlgorithm);
    // Appends aSize bytes at aData.
    procedure Update(aData: PByte; aSize: SizeUInt); overload;
    // Appends aData.
    procedure Update(const aData: TBytes); overload;
    // Hash of all data appended so far; more data can be appended afterwards.
    function Value: TBytes;
    // Zeroes the internal state.
    procedure Clear;
    // Hash function of the transcript.
    property Algorithm: TTLSHashAlgorithm read FAlgorithm;
  end;

  // TLS 1.3 hash and key derivation functions.
  TTLS = record
    // Output length in bytes of aAlgorithm.
    class function HashLength(aAlgorithm: TTLSHashAlgorithm): Integer; static;
    // Hash of aData.
    class function Hash(aAlgorithm: TTLSHashAlgorithm; const aData: TBytes): TBytes; static;
    // HMAC of aData with key aKey.
    class function Hmac(aAlgorithm: TTLSHashAlgorithm; const aKey, aData: TBytes): TBytes; static;
    // HKDF-Extract (RFC 5869 section 2.2); an empty aSalt equals a salt of hash-length zero bytes.
    class function HkdfExtract(aAlgorithm: TTLSHashAlgorithm; const aSalt, aIKM: TBytes): TBytes; static;
    // HKDF-Expand (RFC 5869 section 2.3); raises ETLSKdf when aLength is negative or above 255 hash lengths.
    class function HkdfExpand(aAlgorithm: TTLSHashAlgorithm; const aPRK, aInfo: TBytes; aLength: Integer): TBytes; static;
    // HKDF-Expand-Label (RFC 8446 section 7.1); aLabel is without the 'tls13 ' prefix.
    // Raises ETLSKdf when aLabel is empty or longer than 249 bytes, aContext is longer than 255 bytes,
    // or aLength is outside 0..65535.
    class function HkdfExpandLabel(aAlgorithm: TTLSHashAlgorithm; const aSecret: TBytes; const aLabel: AnsiString;
      const aContext: TBytes; aLength: Integer): TBytes; static;
    // Derive-Secret (RFC 8446 section 7.1); aTranscriptHash is the transcript hash of the messages.
    class function DeriveSecret(aAlgorithm: TTLSHashAlgorithm; const aSecret: TBytes; const aLabel: AnsiString;
      const aTranscriptHash: TBytes): TBytes; static;
    // Finished verify_data (RFC 8446 section 4.4.4) for traffic secret aBaseKey.
    class function FinishedVerifyData(aAlgorithm: TTLSHashAlgorithm; const aBaseKey, aTranscriptHash: TBytes): TBytes; static;
  end;

implementation

resourcestring
  SErrHmacFailed = 'HMAC computation failed';
  SErrExpandLength = 'Invalid HKDF output length: %d';
  SErrLabelLength = 'Invalid HKDF label length: %d (1 to %d bytes)';
  SErrContextLength = 'Invalid HKDF context length: %d';

const
  LabelPrefix = 'tls13 ';


// HMAC over the concatenation of three buffers.
function HmacParts(aAlgorithm: TTLSHashAlgorithm; const aKey: TBytes; aData1: PByte; aSize1: Integer;
  aData2: PByte; aSize2: Integer; aData3: PByte; aSize3: Integer): TBytes;

var
  lDigest256: TSHA256Digest;
  lDigest384: TSHA384Digest;
  lOK: Boolean;

begin
  Result:=nil;
  if aAlgorithm=thaSHA384 then
    begin
    lDigest384:=Default(TSHA384Digest);
    lOK:=TSHA384.HMAC(PByte(aKey),Length(aKey),aData1,aSize1,aData2,aSize2,aData3,aSize3,lDigest384);
    if lOK then
      begin
      SetLength(Result,SizeOf(lDigest384));
      Move(lDigest384,Result[0],SizeOf(lDigest384));
      end;
    FillChar(lDigest384,SizeOf(lDigest384),0);
    end
  else
    begin
    lDigest256:=Default(TSHA256Digest);
    lOK:=TSHA256.HMAC(PByte(aKey),Length(aKey),aData1,aSize1,aData2,aSize2,aData3,aSize3,lDigest256);
    if lOK then
      begin
      SetLength(Result,SizeOf(lDigest256));
      Move(lDigest256,Result[0],SizeOf(lDigest256));
      end;
    FillChar(lDigest256,SizeOf(lDigest256),0);
    end;
  if not lOK then
    raise ETLSKdf.Create(SErrHmacFailed);
end;


{ TTLSTranscriptHash }

procedure TTLSTranscriptHash.Init(aAlgorithm: TTLSHashAlgorithm);

begin
  Clear;
  FAlgorithm:=aAlgorithm;
  if aAlgorithm=thaSHA384 then
    FSHA384.Init
  else
    FSHA256.Init;
end;


procedure TTLSTranscriptHash.Update(aData: PByte; aSize: SizeUInt);

begin
  if aSize=0 then
    Exit;
  if FAlgorithm=thaSHA384 then
    FSHA384.Update(aData,aSize)
  else
    FSHA256.Update(aData,aSize);
end;


procedure TTLSTranscriptHash.Update(const aData: TBytes);

begin
  Update(PByte(aData),Length(aData));
end;


function TTLSTranscriptHash.Value: TBytes;

var
  lSHA256: TSHA256;
  lSHA384: TSHA384;

begin
  Result:=nil;
  if FAlgorithm=thaSHA384 then
    begin
    lSHA384:=FSHA384;
    lSHA384.Final;
    SetLength(Result,SizeOf(lSHA384.Digest));
    Move(lSHA384.Digest,Result[0],SizeOf(lSHA384.Digest));
    FillChar(lSHA384,SizeOf(lSHA384),0);
    end
  else
    begin
    lSHA256:=FSHA256;
    lSHA256.Final;
    SetLength(Result,SizeOf(lSHA256.Digest));
    Move(lSHA256.Digest,Result[0],SizeOf(lSHA256.Digest));
    FillChar(lSHA256,SizeOf(lSHA256),0);
    end;
end;


procedure TTLSTranscriptHash.Clear;

begin
  FillChar(FSHA256,SizeOf(FSHA256),0);
  FillChar(FSHA384,SizeOf(FSHA384),0);
end;


class function TTLS.HashLength(aAlgorithm: TTLSHashAlgorithm): Integer;

begin
  if aAlgorithm=thaSHA384 then
    Result:=SizeOf(TSHA384Digest)
  else
    Result:=SizeOf(TSHA256Digest);
end;


class function TTLS.Hash(aAlgorithm: TTLSHashAlgorithm; const aData: TBytes): TBytes;

var
  lTranscript: TTLSTranscriptHash;

begin
  lTranscript.Init(aAlgorithm);
  lTranscript.Update(aData);
  Result:=lTranscript.Value;
  lTranscript.Clear;
end;


class function TTLS.Hmac(aAlgorithm: TTLSHashAlgorithm; const aKey, aData: TBytes): TBytes;

begin
  Result:=HmacParts(aAlgorithm,aKey,PByte(aData),Length(aData),nil,0,nil,0);
end;


class function TTLS.HkdfExtract(aAlgorithm: TTLSHashAlgorithm; const aSalt, aIKM: TBytes): TBytes;

begin
  Result:=TTLS.Hmac(aAlgorithm,aSalt,aIKM);
end;


class function TTLS.HkdfExpand(aAlgorithm: TTLSHashAlgorithm; const aPRK, aInfo: TBytes; aLength: Integer): TBytes;

var
  lHashLen, lPos, lCount: Integer;
  lBlock: TBytes;
  lCounter: Byte;

begin
  lHashLen:=TTLS.HashLength(aAlgorithm);
  if (aLength<0) or (aLength>255*lHashLen) then
    raise ETLSKdf.CreateFmt(SErrExpandLength,[aLength]);
  Result:=nil;
  SetLength(Result,aLength);
  lBlock:=nil;
  lPos:=0;
  lCounter:=1;
  while lPos<aLength do
    begin
    lBlock:=HmacParts(aAlgorithm,aPRK,PByte(lBlock),Length(lBlock),PByte(aInfo),Length(aInfo),@lCounter,1);
    lCount:=aLength-lPos;
    if lCount>lHashLen then
      lCount:=lHashLen;
    Move(lBlock[0],Result[lPos],lCount);
    Inc(lPos,lCount);
    if lPos<aLength then
      Inc(lCounter);
    end;
  if Length(lBlock)>0 then
    FillChar(lBlock[0],Length(lBlock),0);
end;


class function TTLS.HkdfExpandLabel(aAlgorithm: TTLSHashAlgorithm; const aSecret: TBytes; const aLabel: AnsiString;
  const aContext: TBytes; aLength: Integer): TBytes;

var
  lInfo: TBytes;
  lLabelLen, lPos: Integer;

begin
  if (aLength<0) or (aLength>$FFFF) then
    raise ETLSKdf.CreateFmt(SErrExpandLength,[aLength]);
  lLabelLen:=Length(aLabel);
  if (lLabelLen=0) or (Length(LabelPrefix)+lLabelLen>255) then
    raise ETLSKdf.CreateFmt(SErrLabelLength,[lLabelLen,255-Length(LabelPrefix)]);
  if Length(aContext)>255 then
    raise ETLSKdf.CreateFmt(SErrContextLength,[Length(aContext)]);
  lInfo:=nil;
  SetLength(lInfo,2+1+Length(LabelPrefix)+lLabelLen+1+Length(aContext));
  lInfo[0]:=Byte(aLength shr 8);
  lInfo[1]:=Byte(aLength);
  lInfo[2]:=Byte(Length(LabelPrefix)+lLabelLen);
  Move(PAnsiChar(LabelPrefix)^,lInfo[3],Length(LabelPrefix));
  lPos:=3+Length(LabelPrefix);
  Move(aLabel[1],lInfo[lPos],lLabelLen);
  Inc(lPos,lLabelLen);
  lInfo[lPos]:=Byte(Length(aContext));
  Inc(lPos);
  if Length(aContext)>0 then
    Move(aContext[0],lInfo[lPos],Length(aContext));
  Result:=TTLS.HkdfExpand(aAlgorithm,aSecret,lInfo,aLength);
end;


class function TTLS.DeriveSecret(aAlgorithm: TTLSHashAlgorithm; const aSecret: TBytes; const aLabel: AnsiString;
  const aTranscriptHash: TBytes): TBytes;

begin
  Result:=TTLS.HkdfExpandLabel(aAlgorithm,aSecret,aLabel,aTranscriptHash,TTLS.HashLength(aAlgorithm));
end;


class function TTLS.FinishedVerifyData(aAlgorithm: TTLSHashAlgorithm; const aBaseKey, aTranscriptHash: TBytes): TBytes;

var
  lFinishedKey: TBytes;

begin
  lFinishedKey:=TTLS.HkdfExpandLabel(aAlgorithm,aBaseKey,'finished',nil,TTLS.HashLength(aAlgorithm));
  try
    Result:=TTLS.Hmac(aAlgorithm,lFinishedKey,aTranscriptHash);
  finally
    FillChar(lFinishedKey[0],Length(lFinishedKey),0);
  end;
end;


end.
