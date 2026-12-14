{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Public keys of X.509 certificates and verification of TLS signature schemes (RFC 8446 section 4.2.3).

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Signatures;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, FpTls.Consts, FpTls.Types, FpTls.Der;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, FpTls.Consts, FpTls.Types, FpTls.Der;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Signature scheme code points valid in certificates only (RFC 8446 section 4.2.3).
  TLSSigRsaPkcs1Sha256 = $0401;
  TLSSigRsaPkcs1Sha384 = $0501;
  TLSSigRsaPkcs1Sha512 = $0601;

type
  // Algorithm of a public key.
  TTLSPublicKeyType = (tpkNone, tpkEcP256, tpkEcP384, tpkRSA);

  // Hash function of a signature.
  TTLSSignatureHash = (tshSHA256, tshSHA384, tshSHA512);

  // Padding or signature algorithm used with a public key.
  TTLSSignaturePadding = (tspECDSA, tspPSS, tspPKCS1);

  // Public key of a certificate.
  TTLSPublicKey = record
  private
    FKeyType: TTLSPublicKeyType;
    FPoint: TBytes;
    FModulus: TBytes;
    FExponent: TBytes;
    function DoVerify(aHash: TTLSSignatureHash; aPadding: TTLSSignaturePadding; const aContent, aSignature: TBytes): Boolean;
  public
    // Load the DER SubjectPublicKeyInfo aInfo. EDerError when it is malformed; KeyType is tpkNone for an
    // algorithm or curve this implementation does not support.
    procedure LoadSubjectPublicKeyInfo(const aInfo: TBytes);
    // Load the public key of the DER certificate aCertificate. EDerError when it is malformed.
    procedure LoadFromCertificate(const aCertificate: TBytes);
    // True when signature scheme aScheme fits the key.
    function SupportsScheme(aScheme: Word): Boolean;
    // True when aSignature is a valid signature of aContent with scheme aScheme.
    function VerifyScheme(aScheme: Word; const aContent, aSignature: TBytes): Boolean;
    // True when aSignature is a valid signature of aContent with hash aHash and padding aPadding.
    // ECDSA signatures are DER; PSS uses MGF1 with aHash and a salt of the hash length.
    function Verify(aHash: TTLSSignatureHash; aPadding: TTLSSignaturePadding; const aContent, aSignature: TBytes): Boolean;
    // Algorithm of the key.
    property KeyType: TTLSPublicKeyType read FKeyType;
    // RSA modulus, big-endian without leading zeros.
    property Modulus: TBytes read FModulus;
    // Size of the key in bits.
    function KeyBits: Integer;
  end;

// Hash and padding of signature scheme aScheme; False for a scheme this implementation does not support.
function TLSSchemeParameters(aScheme: Word; out aHash: TTLSSignatureHash; out aPadding: TTLSSignaturePadding): Boolean;
// True when aScheme may sign handshake messages: ECDSA and RSA-PSS with an rsaEncryption key.
function TLSHandshakeScheme(aScheme: Word): Boolean;
// SubjectPublicKeyInfo of the DER certificate aCertificate. EDerError when it is malformed.
function TLSCertificatePublicKeyInfo(const aCertificate: TBytes): TBytes;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Hash.Sha256, System.Hash.Sha512, System.Hash.Ecc, System.Hash.Ecc384, System.Hash.Ecdsa, System.Hash.Rsa;
{$ELSE FPC_DOTTEDUNITS}
uses
  fpsha256, fpsha512, fpecc, fpecc384, fpecdsa, fprsa;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrKeyBits = 'Public key is not a whole number of bytes';
  SErrNoKeyInfo = 'Certificate without subjectPublicKeyInfo';


// Digest of aData with aHash.
function HashBytes(aHash: TTLSSignatureHash; const aData: TBytes): TBytes;

begin
  Result:=nil;
  case aHash of
    tshSHA256: TSHA256.DigestBytes(aData,Result);
    tshSHA384: TSHA384.DigestBytes(aData,Result);
    tshSHA512: TSHA512.DigestBytes(aData,Result);
  end;
end;


// aHash as the ECDSA value of a curve of aSize bytes: the leftmost aSize bytes, or left-padded with zeros.
procedure FitHash(const aHash: TBytes; aOut: PByte; aSize: Integer);

var
  lCount: Integer;

begin
  FillChar(aOut^,aSize,0);
  lCount:=Length(aHash);
  if lCount>aSize then
    lCount:=aSize;
  Move(aHash[0],aOut[aSize-lCount],lCount);
end;


function TLSSchemeParameters(aScheme: Word; out aHash: TTLSSignatureHash; out aPadding: TTLSSignaturePadding): Boolean;

begin
  Result:=True;
  case aScheme of
    TLSSigEcdsaSecp256r1Sha256:
      begin
      aHash:=tshSHA256;
      aPadding:=tspECDSA;
      end;
    TLSSigEcdsaSecp384r1Sha384:
      begin
      aHash:=tshSHA384;
      aPadding:=tspECDSA;
      end;
    TLSSigRsaPssRsaeSha256:
      begin
      aHash:=tshSHA256;
      aPadding:=tspPSS;
      end;
    TLSSigRsaPssRsaeSha384:
      begin
      aHash:=tshSHA384;
      aPadding:=tspPSS;
      end;
    TLSSigRsaPssRsaeSha512:
      begin
      aHash:=tshSHA512;
      aPadding:=tspPSS;
      end;
    TLSSigRsaPkcs1Sha256:
      begin
      aHash:=tshSHA256;
      aPadding:=tspPKCS1;
      end;
    TLSSigRsaPkcs1Sha384:
      begin
      aHash:=tshSHA384;
      aPadding:=tspPKCS1;
      end;
    TLSSigRsaPkcs1Sha512:
      begin
      aHash:=tshSHA512;
      aPadding:=tspPKCS1;
      end;
  else
    aHash:=tshSHA256;
    aPadding:=tspECDSA;
    Result:=False;
  end;
end;


function TLSHandshakeScheme(aScheme: Word): Boolean;

var
  lHash: TTLSSignatureHash;
  lPadding: TTLSSignaturePadding;

begin
  Result:=TLSSchemeParameters(aScheme,lHash,lPadding) and (lPadding<>tspPKCS1);
end;


function TLSCertificatePublicKeyInfo(const aCertificate: TBytes): TBytes;

var
  R, lCert, lTBS, lDummy: TDerReader;
  lTag: Byte;
  I: Integer;

begin
  R.Init(aCertificate);
  lCert:=R.Expect(DerSequence);
  lTBS:=lCert.Expect(DerSequence);
  lTBS.Optional(DerContext,lDummy);
  // serialNumber, signature, issuer, validity, subject
  for I:=1 to 5 do
    lTBS.Next(lTag);
  if lTBS.PeekTag<>DerSequence then
    raise EDerError.Create(SErrNoKeyInfo);
  Result:=lTBS.NextElement;
end;


{ TTLSPublicKey }

procedure TTLSPublicKey.LoadSubjectPublicKeyInfo(const aInfo: TBytes);

var
  R, lInfo, lAlg, lKey, lSeq: TDerReader;
  lAlgorithm, lCurve: String;
  lBits: TBytes;

begin
  Self:=Default(TTLSPublicKey);
  R.Init(aInfo);
  lInfo:=R.Expect(DerSequence);
  R.ExpectEnd;
  lAlg:=lInfo.Expect(DerSequence);
  lAlgorithm:=lAlg.ReadOID;
  lCurve:='';
  if not lAlg.AtEnd and (lAlg.PeekTag=DerOID) then
    lCurve:=lAlg.ReadOID;
  lBits:=lInfo.Expect(DerBitString).Bytes;
  lInfo.ExpectEnd;
  if (Length(lBits)=0) or (lBits[0]<>0) then
    raise EDerError.Create(SErrKeyBits);
  lBits:=Copy(lBits,1,Length(lBits)-1);
  if lAlgorithm=OIDECPublicKey then
    begin
    if (lCurve=OIDSecp256r1) and (Length(lBits)=1+2*ECC_BYTES) and (lBits[0]=4) then
      FKeyType:=tpkEcP256
    else if (lCurve=OIDSecp384r1) and (Length(lBits)=1+2*ECC384_BYTES) and (lBits[0]=4) then
      FKeyType:=tpkEcP384
    else
      Exit;
    FPoint:=lBits;
    end
  else if lAlgorithm=OIDRSAEncryption then
    begin
    lKey.Init(lBits);
    lSeq:=lKey.Expect(DerSequence);
    lKey.ExpectEnd;
    FModulus:=DerStripZeros(lSeq.Expect(DerInteger).Bytes);
    FExponent:=DerStripZeros(lSeq.Expect(DerInteger).Bytes);
    lSeq.ExpectEnd;
    FKeyType:=tpkRSA;
    end;
end;


procedure TTLSPublicKey.LoadFromCertificate(const aCertificate: TBytes);

begin
  LoadSubjectPublicKeyInfo(TLSCertificatePublicKeyInfo(aCertificate));
end;


function TTLSPublicKey.KeyBits: Integer;

var
  lTop: Byte;

begin
  case FKeyType of
    tpkEcP256: Result:=256;
    tpkEcP384: Result:=384;
    tpkRSA:
      begin
      Result:=0;
      if (Length(FModulus)=0) or (FModulus[0]=0) then
        Exit;
      Result:=8*Length(FModulus);
      lTop:=FModulus[0];
      while lTop and $80=0 do
        begin
        Dec(Result);
        lTop:=lTop shl 1;
        end;
      end;
  else
    Result:=0;
  end;
end;


function TTLSPublicKey.SupportsScheme(aScheme: Word): Boolean;

var
  lHash: TTLSSignatureHash;
  lPadding: TTLSSignaturePadding;

begin
  Result:=TLSSchemeParameters(aScheme,lHash,lPadding);
  if not Result then
    Exit;
  case FKeyType of
    tpkEcP256: Result:=aScheme=TLSSigEcdsaSecp256r1Sha256;
    tpkEcP384: Result:=aScheme=TLSSigEcdsaSecp384r1Sha384;
    tpkRSA: Result:=lPadding<>tspECDSA;
  else
    Result:=False;
  end;
end;


function TTLSPublicKey.VerifyScheme(aScheme: Word; const aContent, aSignature: TBytes): Boolean;

var
  lHash: TTLSSignatureHash;
  lPadding: TTLSSignaturePadding;

begin
  Result:=SupportsScheme(aScheme) and TLSSchemeParameters(aScheme,lHash,lPadding)
    and Verify(lHash,lPadding,aContent,aSignature);
end;


function TTLSPublicKey.Verify(aHash: TTLSSignatureHash; aPadding: TTLSSignaturePadding;
  const aContent, aSignature: TBytes): Boolean;

begin
  try
    Result:=DoVerify(aHash,aPadding,aContent,aSignature);
  except
    on E: Exception do
      Result:=False;
  end;
end;


function TTLSPublicKey.DoVerify(aHash: TTLSSignatureHash; aPadding: TTLSSignaturePadding;
  const aContent, aSignature: TBytes): Boolean;

const
  DigestTypes: array[TTLSSignatureHash] of Byte = (RSADigestInfoSHA256, RSADigestInfoSHA384, RSADigestInfoSHA512);

var
  lDigest: TBytes;
  lEccKey: TEccPublicKey;
  lEccHash: TEccHash;
  lEccSignature: TEccSignature;
  lEcc384Key: TEcc384PublicKey;
  lEcc384Hash: TEcc384Hash;
  lEcc384Signature: TEcc384Signature;
  lRSA: TRSA;
  lRSAKey: TX509RSAPublicKey;
  lHashInfo: TRSAHashFuncInfo;
  lModulus, lExponent, lDigestText, lSignatureText: AnsiString;

begin
  Result:=False;
  case FKeyType of
    tpkEcP256:
      begin
      if (aPadding<>tspECDSA) or not TECDSA.SignatureFromDER(aSignature,lEccSignature) then
        Exit;
      if not EccImportX963(PByteBuffer(PByte(FPoint)),Length(FPoint),lEccKey) then
        Exit;
      lDigest:=HashBytes(aHash,aContent);
      FitHash(lDigest,@lEccHash[0],SizeOf(lEccHash));
      Result:=EcdsaVerify(lEccKey,lEccHash,lEccSignature);
      end;
    tpkEcP384:
      begin
      if (aPadding<>tspECDSA) or not TECDSA.SignatureFromDER(aSignature,lEcc384Signature) then
        Exit;
      if not Ecc384ImportX963(PByte(FPoint),Length(FPoint),lEcc384Key) then
        Exit;
      lDigest:=HashBytes(aHash,aContent);
      FitHash(lDigest,@lEcc384Hash[0],SizeOf(lEcc384Hash));
      Result:=Ecdsa384Verify(lEcc384Key,lEcc384Hash,lEcc384Signature);
      end;
    tpkRSA:
      case aPadding of
        tspPSS:
          begin
          if Length(aSignature)<>Length(FModulus) then
            Exit;
          case aHash of
            tshSHA256: lHashInfo.UseSHA256;
            tshSHA384: lHashInfo.UseSHA384;
            tshSHA512: lHashInfo.UseSHA512;
          end;
          lRSAKey.Modulus:=FModulus;
          lRSAKey.Exponent:=FExponent;
          RSACreate(lRSA);
          try
            RSAInitFromPublicKey(lRSA,lRSAKey);
            Result:=RSASSA_PSS_Verify(lRSA,PByte(aContent),Length(aContent),@lHashInfo,PByte(aSignature),
              Length(HashBytes(aHash,nil)))=0;
          finally
            RSAFree(lRSA);
          end;
          end;
        tspPKCS1:
          begin
          lDigest:=HashBytes(aHash,aContent);
          SetString(lModulus,PAnsiChar(PByte(FModulus)),Length(FModulus));
          SetString(lExponent,PAnsiChar(PByte(FExponent)),Length(FExponent));
          SetString(lDigestText,PAnsiChar(PByte(lDigest)),Length(lDigest));
          SetString(lSignatureText,PAnsiChar(PByte(aSignature)),Length(aSignature));
          Result:=RsaVerify(lModulus,lExponent,lDigestText,lSignatureText,DigestTypes[aHash]);
          end;
      else
        Result:=False;
      end;
  else
    Result:=False;
  end;
end;


end.
