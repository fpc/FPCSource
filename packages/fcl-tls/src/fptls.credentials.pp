{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS server credentials: certificate chain and EC P-256, EC P-384 or RSA private key loaded from PEM or DER.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.Credentials;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Hash.Utils, System.Hash.Tls.Kdf, System.Hash.Ecc, System.Hash.Ecc384,
  System.Hash.Ecdsa,
  System.Hash.Rsa, System.Hash.Pem, FpTls.Consts, FpTls.Types, FpTls.Der, FpTls.Server;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fphashutils, fptlskdf, fpecc, fpecc384, fpecdsa, fprsa, fppem, FpTls.Consts, FpTls.Types, FpTls.Der,
  FpTls.Server;
{$ENDIF FPC_DOTTEDUNITS}

type
  ETLSCredentials = class(Exception);

  // Algorithm of the private key.
  TTLSKeyType = (tktNone, tktECDSA, tktRSA);
  // Curve of an EC private key.
  TTLSEcCurve = (tecNone, tecP256, tecP384);

  // Certificate chain and private key of a server, loaded from PEM or DER data or files.
  TTLSKeyCredentials = class(TTLSServerCredentials)
  private
    FChain: TTLSCertificateChain;
    FKeyType: TTLSKeyType;
    FEccCurve: TTLSEcCurve;
    FEccKey: TEccPrivateKey;
    FEcc384Key: TEcc384PrivateKey;
    FRSA: TRSA;
    FRSAModulus: TBytes;
    procedure ClearKey;
    procedure LoadECKey(var aKey: TDerReader; const aCurveOID: String);
    procedure LoadPrivateKeyDER(const aDER: TBytes);
    procedure CheckCertificateKey;
  public
    // Credentials without certificate or key.
    constructor Create;
    // Wipe the private key.
    destructor Destroy; override;
    // Replace the chain with the certificates in aData: PEM CERTIFICATE blocks, or concatenated DER certificates.
    // The server certificate comes first. ETLSCredentials when aData has no certificate or a malformed one.
    procedure LoadCertificates(const aData: TBytes);
    // LoadCertificates with the contents of aFileName.
    procedure LoadCertificatesFromFile(const aFileName: String);
    // Replace the key with the private key in aData: PEM or DER, PKCS#8, PKCS#1 (RSA) or SEC1 (EC).
    // An encrypted key is decrypted with aPassword: PKCS#8 PBES2 (PBKDF2, AES-CBC) or PEM with a DEK-Info AES-CBC header.
    // ETLSCredentials for a malformed or unsupported key, a missing or wrong password, or a curve other than P-256 or P-384.
    procedure LoadPrivateKey(const aData: TBytes; const aPassword: String = '');
    // LoadPrivateKey with the contents of aFileName.
    procedure LoadPrivateKeyFromFile(const aFileName: String; const aPassword: String = '');
    // ETLSCredentials when the chain or key is missing, or the key does not belong to the first certificate.
    procedure Validate;
    // The loaded chain.
    function CertificateChain: TTLSCertificateChain; override;
    // ecdsa_secp256r1_sha256 or ecdsa_secp384r1_sha384 for an EC key, after the curve;
    // rsa_pss_rsae_sha256, _sha384 and _sha512 for an RSA key large enough.
    function SignatureSchemes: TTLSSignatureSchemes; override;
    // Signature of aData with aScheme; empty when aScheme does not fit the key or signing fails.
    function Sign(aScheme: Word; const aData: TBytes): TBytes; override;
    // Algorithm of the loaded key.
    property KeyType: TTLSKeyType read FKeyType;
    // Curve of the loaded EC key; tecNone for another key type.
    property EcCurve: TTLSEcCurve read FEccCurve;
  end;

// Contents of aFileName.
function TLSReadFileBytes(const aFileName: String): TBytes;
// True when aData starts, after white space, with a PEM boundary line.
function TLSIsPEM(const aData: TBytes): Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  Fcl.BaseNEnc, System.Hash.Aes, System.Hash.Sha256, System.Hash.Sha512, System.Hash.Hmac, System.Hash.Md5;
{$ELSE FPC_DOTTEDUNITS}
uses
  basenenc, fpaes, fpsha256, fpsha512, hmac, md5;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrNoCertificate = 'No certificate found';
  SErrCertificateKeyBits = 'Certificate public key is not a whole number of bytes';
  SErrKeyFormat = 'Not a PKCS#8, PKCS#1 or SEC1 private key';
  SErrBadCertificate = 'Malformed certificate: %s';
  SErrNoKey = 'No private key found';
  SErrPasswordRequired = 'The private key is encrypted: a password is required';
  SErrWrongPassword = 'Wrong password, or corrupt encrypted private key';
  SErrUnsupportedEncryption = 'Unsupported private key encryption %s';
  SErrKeyIterations = 'Unsupported PBKDF2 iteration count %d';
  SErrPemKey = 'Malformed PEM private key: %s';
  SErrBadKey = 'Malformed private key: %s';
  SErrUnsupportedKey = 'Unsupported private key algorithm %s';
  SErrUnsupportedCurve = 'Unsupported EC curve %s: only P-256 (secp256r1) and P-384 (secp384r1) are supported';
  SErrUnsupportedCertKey = 'Unsupported certificate key algorithm %s';
  SErrKeyMismatch = 'The private key does not belong to the certificate';
  SErrNoChain = 'No certificate loaded';
  SErrNoPrivateKey = 'No private key loaded';

const
  PemBegin = '-----BEGIN ';
  PemEnd = '-----END ';
  PemDashes = '-----';
  PemKeySuffix = 'PRIVATE KEY';
  PemEncryptedKey = 'ENCRYPTED PRIVATE KEY';
  PemDekInfo = 'DEK-INFO';
  MaxIterations = 10000000;

  OIDPBES2 = '1.2.840.113549.1.5.13';
  OIDPBKDF2 = '1.2.840.113549.1.5.12';
  OIDHmacWithSHA1 = '1.2.840.113549.2.7';
  OIDHmacWithSHA256 = '1.2.840.113549.2.9';
  OIDHmacWithSHA384 = '1.2.840.113549.2.10';
  OIDHmacWithSHA512 = '1.2.840.113549.2.11';
  OIDAES128CBC = '2.16.840.1.101.3.4.1.2';
  OIDAES192CBC = '2.16.840.1.101.3.4.1.22';
  OIDAES256CBC = '2.16.840.1.101.3.4.1.42';

type
  // Pseudo-random function of PBKDF2.
  TKeyPrf = (kpSHA1, kpSHA256, kpSHA384, kpSHA512);


function TLSReadFileBytes(const aFileName: String): TBytes;

var
  lStream: TFileStream;

begin
  Result:=nil;
  lStream:=TFileStream.Create(aFileName,fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result,lStream.Size);
    if Length(Result)>0 then
      lStream.ReadBuffer(Result[0],Length(Result));
  finally
    lStream.Free;
  end;
end;


function TLSIsPEM(const aData: TBytes): Boolean;

var
  I: Integer;
  lText: AnsiString;

begin
  I:=0;
  while (I<Length(aData)) and (aData[I] in [9,10,13,32]) do
    Inc(I);
  Result:=Length(aData)-I>=Length(PemBegin);
  if Result then
    begin
    SetString(lText,PAnsiChar(@aData[I]),Length(PemBegin));
    Result:=lText=PemBegin;
    end;
end;


// aData as a single-byte string.
function BytesToText(const aData: TBytes): AnsiString;

begin
  Result:='';
  SetLength(Result,Length(aData));
  if Length(aData)>0 then
    Move(aData[0],Result[1],Length(aData));
end;


// Contents of the subjectPublicKeyInfo of the DER certificate aCertificate: algorithm OID, curve OID and key bits.
procedure ReadCertificateKey(const aCertificate: TBytes; out aAlgorithm, aParameter: String; out aKey: TBytes);

var
  R, lCert, lTBS, lInfo, lAlg, lDummy, lBits: TDerReader;
  lTag: Byte;
  I: Integer;

begin
  aParameter:='';
  R.Init(aCertificate);
  lCert:=R.Expect(DerSequence);
  lTBS:=lCert.Expect(DerSequence);
  lTBS.Optional(DerContext,lDummy);
  for I:=1 to 5 do
    lTBS.Next(lTag);
  lInfo:=lTBS.Expect(DerSequence);
  lAlg:=lInfo.Expect(DerSequence);
  aAlgorithm:=lAlg.ReadOID;
  if not lAlg.AtEnd and (lAlg.PeekTag=DerOID) then
    aParameter:=lAlg.ReadOID;
  lBits:=lInfo.Expect(DerBitString);
  aKey:=lBits.Bytes;
  if (Length(aKey)=0) or (aKey[0]<>0) then
    raise EDerError.Create(SErrCertificateKeyBits);
  aKey:=Copy(aKey,1,Length(aKey)-1);
end;


// Zero the contents of aData.
procedure Wipe(var aData: TBytes);

begin
  if Length(aData)>0 then
    FillChar(aData[0],Length(aData),0);
end;


// The first PEM block whose label ends in PRIVATE KEY: its label, DEK-Info header value and decoded contents.
// False when there is no such block.
function ReadPemKey(const aText: AnsiString; out aLabel, aDekInfo: AnsiString; out aDER: TBytes): Boolean;

var
  lLines: TStringList;
  I, lColon: Integer;
  lLine, lBase64: AnsiString;
  lInBlock: Boolean;

begin
  Result:=False;
  aLabel:='';
  aDekInfo:='';
  aDER:=nil;
  lBase64:='';
  lInBlock:=False;
  lLines:=TStringList.Create;
  try
    lLines.Text:=aText;
    for I:=0 to lLines.Count-1 do
      begin
      lLine:=Trim(lLines[I]);
      if not lInBlock then
        begin
        if lLine.StartsWith(PemBegin) and lLine.EndsWith(PemDashes)
           and (Length(lLine)>Length(PemBegin)+Length(PemDashes)) then
          begin
          aLabel:=Copy(lLine,Length(PemBegin)+1,Length(lLine)-Length(PemBegin)-Length(PemDashes));
          lInBlock:=aLabel.EndsWith(PemKeySuffix);
          end;
        end
      else if lLine.StartsWith(PemEnd) then
        begin
        if lLine<>PemEnd+aLabel+PemDashes then
          raise ETLSCredentials.CreateFmt(SErrPemKey,[lLine]);
        aDER:=Base64.Decode(lBase64,True);
        Exit(True);
        end
      else
        begin
        lColon:=Pos(':',lLine);
        if lColon=0 then
          lBase64:=lBase64+lLine
        else if UpperCase(Trim(Copy(lLine,1,lColon-1)))=PemDekInfo then
          aDekInfo:=Trim(Copy(lLine,lColon+1,Length(lLine)));
        end;
      end;
    if lInBlock then
      raise ETLSCredentials.CreateFmt(SErrPemKey,[PemEnd+aLabel+PemDashes+' missing']);
  finally
    if Length(lBase64)>0 then
      FillChar(lBase64[1],Length(lBase64),0);
    lLines.Free;
  end;
end;


// True when aDER is a SEQUENCE that starts with a SEQUENCE, as an EncryptedPrivateKeyInfo does.
function IsEncryptedPrivateKeyInfo(const aDER: TBytes): Boolean;

var
  R, lSeq: TDerReader;

begin
  try
    R.Init(aDER);
    lSeq:=R.Expect(DerSequence);
    Result:=R.AtEnd and not lSeq.AtEnd and (lSeq.PeekTag=DerSequence);
  except
    on E: EDerError do
      Result:=False;
  end;
end;


// HMAC of the aSize bytes at aData with the key aKey and the hash of aPrf.
function KeyPrf(aPrf: TKeyPrf; const aKey: TBytes; aData: PByte; aSize: Integer): TBytes;

var
  l1: THMACSHA1Digest;
  l256: TSHA256Digest;
  l384: TSHA384Digest;
  l512: TSHA512Digest;
  lKey, lData: RawByteString;

begin
  Result:=nil;
  case aPrf of
    kpSHA1:
      begin
      SetString(lKey,PAnsiChar(PByte(aKey)),Length(aKey));
      SetString(lData,PAnsiChar(aData),aSize);
      l1:=HMACSHA1Digest(lKey,lData);
      FillChar(lKey[1],Length(lKey),0);
      SetLength(Result,SizeOf(l1));
      Move(l1,Result[0],SizeOf(l1));
      end;
    kpSHA256:
      begin
      TSHA256.HMAC(PByte(aKey),Length(aKey),aData,aSize,l256);
      SetLength(Result,SizeOf(l256));
      Move(l256,Result[0],SizeOf(l256));
      end;
    kpSHA384:
      begin
      TSHA384.HMAC(PByte(aKey),Length(aKey),aData,aSize,l384);
      SetLength(Result,SizeOf(l384));
      Move(l384,Result[0],SizeOf(l384));
      end;
    kpSHA512:
      begin
      TSHA512.HMAC(PByte(aKey),Length(aKey),aData,aSize,l512);
      SetLength(Result,SizeOf(l512));
      Move(l512,Result[0],SizeOf(l512));
      end;
  end;
end;


// PBKDF2 (RFC 8018) of aPassword and aSalt: aLength bytes after aIterations rounds of the HMAC of aPrf.
function PBKDF2(aPrf: TKeyPrf; const aPassword, aSalt: TBytes; aIterations, aLength: Integer): TBytes;

var
  lInput, lU, lT: TBytes;
  lBlock, I, J, lPos, lCount: Integer;

begin
  Result:=nil;
  SetLength(Result,aLength);
  lInput:=nil;
  SetLength(lInput,Length(aSalt)+4);
  if Length(aSalt)>0 then
    Move(aSalt[0],lInput[0],Length(aSalt));
  lPos:=0;
  lBlock:=1;
  while lPos<aLength do
    begin
    lInput[Length(aSalt)]:=Byte(lBlock shr 24);
    lInput[Length(aSalt)+1]:=Byte(lBlock shr 16);
    lInput[Length(aSalt)+2]:=Byte(lBlock shr 8);
    lInput[Length(aSalt)+3]:=Byte(lBlock);
    lU:=KeyPrf(aPrf,aPassword,PByte(lInput),Length(lInput));
    lT:=Copy(lU);
    for I:=2 to aIterations do
      begin
      lU:=KeyPrf(aPrf,aPassword,PByte(lU),Length(lU));
      for J:=0 to Length(lT)-1 do
        lT[J]:=lT[J] xor lU[J];
      end;
    lCount:=Length(lT);
    if lCount>aLength-lPos then
      lCount:=aLength-lPos;
    Move(lT[0],Result[lPos],lCount);
    Inc(lPos,lCount);
    Inc(lBlock);
    Wipe(lU);
    Wipe(lT);
    end;
end;


// Decrypt aData with AES-CBC, aKey and aIV, and strip the PKCS#7 padding.
// ETLSCredentials when the padding or the decrypted DER is wrong.
function DecryptKeyData(const aKey, aIV, aData: TBytes): TBytes;

var
  lAES: TAES;
  lIV: TAESBlock;
  lPad, I: Integer;
  lOK: Boolean;
  R: TDerReader;

begin
  if (Length(aIV)<>AESBlockSize) or (Length(aData)=0) or ((Length(aData) mod AESBlockSize)<>0) then
    raise ETLSCredentials.Create(SErrWrongPassword);
  Move(aIV[0],lIV,AESBlockSize);
  Result:=Copy(aData);
  lAES.Init(aKey);
  try
    lAES.DecryptCBC(lIV,PByte(Result),PByte(Result),Length(Result));
  finally
    lAES.Clear;
  end;
  lPad:=Result[Length(Result)-1];
  lOK:=(lPad>=1) and (lPad<=AESBlockSize);
  if lOK then
    for I:=Length(Result)-lPad to Length(Result)-1 do
      lOK:=lOK and (Result[I]=lPad);
  if lOK then
    begin
    SetLength(Result,Length(Result)-lPad);
    try
      R.Init(Result);
      R.Expect(DerSequence);
      R.ExpectEnd;
    except
      on E: EDerError do
        lOK:=False;
    end;
    end;
  if not lOK then
    begin
    Wipe(Result);
    raise ETLSCredentials.Create(SErrWrongPassword);
    end;
end;


// Key length of the AES-CBC cipher with OID aOID; 0 for another cipher.
function AESKeyLength(const aOID: String): Integer;

begin
  if aOID=OIDAES128CBC then
    Result:=16
  else if aOID=OIDAES192CBC then
    Result:=24
  else if aOID=OIDAES256CBC then
    Result:=32
  else
    Result:=0;
end;


// Private key inside the PKCS#8 EncryptedPrivateKeyInfo aDER, decrypted with aPassword.
function DecryptPKCS8(const aDER, aPassword: TBytes): TBytes;

var
  R, lInfo, lAlg, lParams, lKdf, lKdfParams, lPrfAlg, lCipher: TDerReader;
  lOID: String;
  lSalt, lIV, lKey: TBytes;
  lIterations, lKeyLen, lAESLen: Integer;
  lPrf: TKeyPrf;

begin
  if Length(aPassword)=0 then
    raise ETLSCredentials.Create(SErrPasswordRequired);
  R.Init(aDER);
  lInfo:=R.Expect(DerSequence);
  R.ExpectEnd;
  lAlg:=lInfo.Expect(DerSequence);
  lOID:=lAlg.ReadOID;
  if lOID<>OIDPBES2 then
    raise ETLSCredentials.CreateFmt(SErrUnsupportedEncryption,[lOID]);
  lParams:=lAlg.Expect(DerSequence);
  lKdf:=lParams.Expect(DerSequence);
  lOID:=lKdf.ReadOID;
  if lOID<>OIDPBKDF2 then
    raise ETLSCredentials.CreateFmt(SErrUnsupportedEncryption,[lOID]);
  lKdfParams:=lKdf.Expect(DerSequence);
  lSalt:=lKdfParams.Expect(DerOctetString).Bytes;
  lIterations:=lKdfParams.ReadSmallInt;
  if (lIterations<1) or (lIterations>MaxIterations) then
    raise ETLSCredentials.CreateFmt(SErrKeyIterations,[lIterations]);
  lKeyLen:=0;
  if not lKdfParams.AtEnd and (lKdfParams.PeekTag=DerInteger) then
    lKeyLen:=lKdfParams.ReadSmallInt;
  lPrf:=kpSHA1;
  if not lKdfParams.AtEnd then
    begin
    lPrfAlg:=lKdfParams.Expect(DerSequence);
    lOID:=lPrfAlg.ReadOID;
    if lOID=OIDHmacWithSHA256 then
      lPrf:=kpSHA256
    else if lOID=OIDHmacWithSHA384 then
      lPrf:=kpSHA384
    else if lOID=OIDHmacWithSHA512 then
      lPrf:=kpSHA512
    else if lOID<>OIDHmacWithSHA1 then
      raise ETLSCredentials.CreateFmt(SErrUnsupportedEncryption,[lOID]);
    end;
  lCipher:=lParams.Expect(DerSequence);
  lOID:=lCipher.ReadOID;
  lAESLen:=AESKeyLength(lOID);
  if (lAESLen=0) or ((lKeyLen<>0) and (lKeyLen<>lAESLen)) then
    raise ETLSCredentials.CreateFmt(SErrUnsupportedEncryption,[lOID]);
  lIV:=lCipher.Expect(DerOctetString).Bytes;
  lKey:=PBKDF2(lPrf,aPassword,lSalt,lIterations,lAESLen);
  try
    Result:=DecryptKeyData(lKey,lIV,lInfo.Expect(DerOctetString).Bytes);
  finally
    Wipe(lKey);
  end;
end;


// Private key inside the PEM contents aDER with the DEK-Info header aDekInfo, decrypted with aPassword.
function DecryptPemKey(const aDER: TBytes; const aDekInfo: AnsiString; const aPassword: TBytes): TBytes;

var
  lCipher: AnsiString;
  lIV, lKey: TBytes;
  lKeyLen, lPos, lCount, lComma: Integer;
  lContext: TMD5Context;
  lDigest: TMD5Digest;
  lFirst: Boolean;

begin
  if Length(aPassword)=0 then
    raise ETLSCredentials.Create(SErrPasswordRequired);
  lComma:=Pos(',',aDekInfo);
  if lComma=0 then
    raise ETLSCredentials.CreateFmt(SErrPemKey,[aDekInfo]);
  lCipher:=UpperCase(Trim(Copy(aDekInfo,1,lComma-1)));
  if lCipher='AES-128-CBC' then
    lKeyLen:=16
  else if lCipher='AES-192-CBC' then
    lKeyLen:=24
  else if lCipher='AES-256-CBC' then
    lKeyLen:=32
  else
    raise ETLSCredentials.CreateFmt(SErrUnsupportedEncryption,[lCipher]);
  lIV:=HexStrToBytes(Trim(Copy(aDekInfo,lComma+1,Length(aDekInfo))));
  if Length(lIV)<>AESBlockSize then
    raise ETLSCredentials.CreateFmt(SErrPemKey,[aDekInfo]);
  lKey:=nil;
  SetLength(lKey,lKeyLen);
  lPos:=0;
  lFirst:=True;
  while lPos<lKeyLen do
    begin
    MD5Init(lContext);
    if not lFirst then
      MD5Update(lContext,lDigest,SizeOf(lDigest));
    MD5Update(lContext,PByte(aPassword)^,Length(aPassword));
    MD5Update(lContext,lIV[0],8);
    MD5Final(lContext,lDigest);
    lCount:=SizeOf(lDigest);
    if lCount>lKeyLen-lPos then
      lCount:=lKeyLen-lPos;
    Move(lDigest,lKey[lPos],lCount);
    Inc(lPos,lCount);
    lFirst:=False;
    end;
  FillChar(lDigest,SizeOf(lDigest),0);
  try
    Result:=DecryptKeyData(lKey,lIV,aDER);
  finally
    Wipe(lKey);
  end;
end;


{ TTLSKeyCredentials }

constructor TTLSKeyCredentials.Create;

begin
  inherited Create;
  RSACreate(FRSA);
end;


destructor TTLSKeyCredentials.Destroy;

begin
  ClearKey;
  RSAFree(FRSA);
  inherited Destroy;
end;


procedure TTLSKeyCredentials.ClearKey;

begin
  FillChar(FEccKey,SizeOf(FEccKey),0);
  FillChar(FEcc384Key,SizeOf(FEcc384Key),0);
  FEccCurve:=tecNone;
  RSAFree(FRSA);
  RSACreate(FRSA);
  FRSAModulus:=nil;
  FKeyType:=tktNone;
end;


procedure TTLSKeyCredentials.LoadCertificates(const aData: TBytes);

var
  lCount: Integer;
  lChain: TTLSCertificateChain;
  lPemCerts: TPemDERList;
  lCert: TBytes;
  R: TDerReader;

  procedure Add(const aCert: TBytes);

  var
    lCheck: TDerReader;

  begin
    lCheck.Init(aCert);
    try
      lCheck.Expect(DerSequence);
      lCheck.ExpectEnd;
    except
      on E: EDerError do
        raise ETLSCredentials.CreateFmt(SErrBadCertificate,[E.Message]);
    end;
    lCount:=Length(lChain);
    SetLength(lChain,lCount+1);
    lChain[lCount]:=aCert;
  end;

begin
  lChain:=nil;
  if TLSIsPEM(aData) then
    begin
    try
      lPemCerts:=PemLoadCertificates(BytesToText(aData));
    except
      on E: EHashUtil do
        raise ETLSCredentials.CreateFmt(SErrBadCertificate,[E.Message]);
    end;
    for lCert in lPemCerts do
      begin
      if Length(lCert)=0 then
        raise ETLSCredentials.CreateFmt(SErrBadCertificate,['PEM']);
      Add(lCert);
      end;
    end
  else
    begin
    R.Init(aData);
    try
      while not R.AtEnd do
        begin
        Add(R.NextElement);
        end;
    except
      on E: EDerError do
        raise ETLSCredentials.CreateFmt(SErrBadCertificate,[E.Message]);
    end;
    end;
  if Length(lChain)=0 then
    raise ETLSCredentials.Create(SErrNoCertificate);
  FChain:=lChain;
end;


procedure TTLSKeyCredentials.LoadCertificatesFromFile(const aFileName: String);

begin
  LoadCertificates(TLSReadFileBytes(aFileName));
end;


procedure TTLSKeyCredentials.LoadECKey(var aKey: TDerReader; const aCurveOID: String);

var
  lRaw, lPrivate: TBytes;
  lParams: TDerReader;
  lOID: String;

begin
  if aKey.ReadSmallInt<>1 then
    raise EDerError.Create(SErrKeyFormat);
  lRaw:=aKey.Expect(DerOctetString).Bytes;
  lPrivate:=DerStripZeros(lRaw);
  Wipe(lRaw);
  try
    lOID:=aCurveOID;
    if aKey.Optional(DerContext,lParams) then
      begin
      lOID:=lParams.ReadOID;
      if (aCurveOID<>'') and (lOID<>aCurveOID) then
        raise EDerError.Create(SErrKeyFormat);
      end;
    if lOID=OIDSecp256r1 then
      begin
      if Length(lPrivate)>ECC_BYTES then
        raise EDerError.Create(SErrKeyFormat);
      FillChar(FEccKey,SizeOf(FEccKey),0);
      Move(lPrivate[0],FEccKey[ECC_BYTES-Length(lPrivate)],Length(lPrivate));
      FEccCurve:=tecP256;
      end
    else if lOID=OIDSecp384r1 then
      begin
      if Length(lPrivate)>ECC384_BYTES then
        raise EDerError.Create(SErrKeyFormat);
      FillChar(FEcc384Key,SizeOf(FEcc384Key),0);
      Move(lPrivate[0],FEcc384Key[ECC384_BYTES-Length(lPrivate)],Length(lPrivate));
      FEccCurve:=tecP384;
      end
    else if lOID='' then
      raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,['(none)'])
    else
      raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,[lOID]);
    FKeyType:=tktECDSA;
  finally
    FillChar(lPrivate[0],Length(lPrivate),0);
  end;
end;


procedure TTLSKeyCredentials.LoadPrivateKeyDER(const aDER: TBytes);

var
  R, lKey, lProbe, lAlg, lInner: TDerReader;
  lVersion: Integer;
  lAlgorithm, lCurve: String;
  lRSAKey: TX509RSAPrivateKey;
  lInnerDER: TBytes;

begin
  R.Init(aDER);
  lKey:=R.Expect(DerSequence);
  R.ExpectEnd;
  lProbe:=lKey;
  lVersion:=lProbe.ReadSmallInt;
  if (lVersion=1) and (lProbe.PeekTag=DerOctetString) then
    begin
    LoadECKey(lKey,'');
    Exit;
    end;
  if (lVersion=0) and (lProbe.PeekTag=DerSequence) then
    begin
    lKey:=lProbe;
    lAlg:=lKey.Expect(DerSequence);
    lAlgorithm:=lAlg.ReadOID;
    if lAlgorithm=OIDECPublicKey then
      begin
      lCurve:=lAlg.ReadOID;
      if (lCurve<>OIDSecp256r1) and (lCurve<>OIDSecp384r1) then
        raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,[lCurve]);
      lInnerDER:=lKey.Expect(DerOctetString).Bytes;
      try
        lInner.Init(lInnerDER);
        lInner:=lInner.Expect(DerSequence);
        LoadECKey(lInner,lCurve);
      finally
        Wipe(lInnerDER);
      end;
      Exit;
      end;
    if lAlgorithm<>OIDRSAEncryption then
      raise ETLSCredentials.CreateFmt(SErrUnsupportedKey,[lAlgorithm]);
    end
  else if (lVersion<>0) or (lProbe.PeekTag<>DerInteger) then
    raise EDerError.Create(SErrKeyFormat);
  X509RsaPrivateKeyInitFromDER(lRSAKey,aDER);
  try
    RSAInitFromX509PrivateKey(FRSA,lRSAKey);
    FRSAModulus:=DerStripZeros(lRSAKey.Modulus);
    FKeyType:=tktRSA;
  finally
    Wipe(lRSAKey.PrivateExponent);
    Wipe(lRSAKey.Prime1);
    Wipe(lRSAKey.Prime2);
    Wipe(lRSAKey.Exponent1);
    Wipe(lRSAKey.Exponent2);
    Wipe(lRSAKey.Coefficient);
  end;
end;


procedure TTLSKeyCredentials.LoadPrivateKey(const aData: TBytes; const aPassword: String);

var
  lText, lLabel, lDekInfo: AnsiString;
  lUTF8: RawByteString;
  lDER, lPlain, lPassword: TBytes;

begin
  ClearKey;
  lDER:=nil;
  lPlain:=nil;
  lPassword:=nil;
  lUTF8:=UTF8Encode(aPassword);
  SetLength(lPassword,Length(lUTF8));
  if Length(lUTF8)>0 then
    begin
    Move(lUTF8[1],lPassword[0],Length(lUTF8));
    FillChar(lUTF8[1],Length(lUTF8),0);
    end;
  try
    try
      if TLSIsPEM(aData) then
        begin
        lText:=BytesToText(aData);
        try
          if not ReadPemKey(lText,lLabel,lDekInfo,lDER) then
            raise ETLSCredentials.Create(SErrNoKey);
        finally
          FillChar(lText[1],Length(lText),0);
        end;
        if lLabel=PemEncryptedKey then
          lPlain:=DecryptPKCS8(lDER,lPassword)
        else if lDekInfo<>'' then
          lPlain:=DecryptPemKey(lDER,lDekInfo,lPassword)
        else
          lPlain:=Copy(lDER);
        end
      else if IsEncryptedPrivateKeyInfo(aData) then
        lPlain:=DecryptPKCS8(aData,lPassword)
      else
        lPlain:=Copy(aData);
      if Length(lPlain)=0 then
        raise ETLSCredentials.Create(SErrNoKey);
      LoadPrivateKeyDER(lPlain);
    except
      on E: ETLSCredentials do
        begin
        ClearKey;
        raise;
        end;
      on E: Exception do
        begin
        ClearKey;
        raise ETLSCredentials.CreateFmt(SErrBadKey,[E.Message]);
        end;
    end;
  finally
    Wipe(lDER);
    Wipe(lPlain);
    Wipe(lPassword);
  end;
end;


procedure TTLSKeyCredentials.LoadPrivateKeyFromFile(const aFileName: String; const aPassword: String);

var
  lData: TBytes;

begin
  lData:=TLSReadFileBytes(aFileName);
  try
    LoadPrivateKey(lData,aPassword);
  finally
    if Length(lData)>0 then
      FillChar(lData[0],Length(lData),0);
  end;
end;


procedure TTLSKeyCredentials.CheckCertificateKey;

var
  lAlgorithm, lParameter: String;
  lKey: TBytes;
  lCertKey, lOwnKey: TEccPublicKey;
  lCert384, lOwn384: TEcc384PublicKey;
  lOK: Boolean;
  R, lSeq: TDerReader;

begin
  try
    ReadCertificateKey(FChain[0],lAlgorithm,lParameter,lKey);
  except
    on E: EDerError do
      raise ETLSCredentials.CreateFmt(SErrBadCertificate,[E.Message]);
  end;
  if (lAlgorithm<>OIDECPublicKey) and (lAlgorithm<>OIDRSAEncryption) then
    raise ETLSCredentials.CreateFmt(SErrUnsupportedCertKey,[lAlgorithm]);
  lOK:=False;
  case FKeyType of
    tktECDSA:
      begin
      if lAlgorithm<>OIDECPublicKey then
        raise ETLSCredentials.Create(SErrKeyMismatch);
      if (lParameter<>OIDSecp256r1) and (lParameter<>OIDSecp384r1) then
        raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,[lParameter]);
      if (lParameter=OIDSecp256r1) and (FEccCurve=tecP256) then
        begin
        EccPublicKeyFromPrivateKey(lOwnKey,FEccKey);
        if Length(lKey)=1+2*ECC_BYTES then
          lOK:=EccImportX963(PByteBuffer(PByte(lKey)),Length(lKey),lCertKey)
        else if Length(lKey)=SizeOf(lCertKey) then
          begin
          Move(lKey[0],lCertKey,SizeOf(lCertKey));
          lOK:=True;
          end;
        lOK:=lOK and ConstantTimeEqual(@lCertKey,@lOwnKey,SizeOf(lCertKey));
        end
      else if (lParameter=OIDSecp384r1) and (FEccCurve=tecP384) then
        begin
        Ecc384PublicKeyFromPrivateKey(lOwn384,FEcc384Key);
        if Length(lKey)=1+2*ECC384_BYTES then
          lOK:=Ecc384ImportX963(PByte(lKey),Length(lKey),lCert384)
        else if Length(lKey)=SizeOf(lCert384) then
          begin
          Move(lKey[0],lCert384,SizeOf(lCert384));
          lOK:=True;
          end;
        lOK:=lOK and ConstantTimeEqual(@lCert384,@lOwn384,SizeOf(lCert384));
        end;
      end;
    tktRSA:
      begin
      if lAlgorithm<>OIDRSAEncryption then
        raise ETLSCredentials.Create(SErrKeyMismatch);
      try
        R.Init(lKey);
        lSeq:=R.Expect(DerSequence);
        lKey:=DerStripZeros(lSeq.Expect(DerInteger).Bytes);
      except
        on E: EDerError do
          raise ETLSCredentials.CreateFmt(SErrBadCertificate,[E.Message]);
      end;
      lOK:=(Length(lKey)=Length(FRSAModulus)) and CompareMem(@lKey[0],@FRSAModulus[0],Length(lKey));
      end;
  else
    lOK:=False;
  end;
  if not lOK then
    raise ETLSCredentials.Create(SErrKeyMismatch);
end;


procedure TTLSKeyCredentials.Validate;

begin
  if Length(FChain)=0 then
    raise ETLSCredentials.Create(SErrNoChain);
  if FKeyType=tktNone then
    raise ETLSCredentials.Create(SErrNoPrivateKey);
  CheckCertificateKey;
end;


function TTLSKeyCredentials.CertificateChain: TTLSCertificateChain;

begin
  Result:=FChain;
end;


function TTLSKeyCredentials.SignatureSchemes: TTLSSignatureSchemes;

begin
  case FKeyType of
    tktECDSA:
      if FEccCurve=tecP384 then
        Result:=[TLSSigEcdsaSecp384r1Sha384]
      else
        Result:=[TLSSigEcdsaSecp256r1Sha256];
    tktRSA:
      if FRSA.ModulusLen>=2*64+2 then
        Result:=[TLSSigRsaPssRsaeSha256,TLSSigRsaPssRsaeSha384,TLSSigRsaPssRsaeSha512]
      else
        Result:=[TLSSigRsaPssRsaeSha256,TLSSigRsaPssRsaeSha384];
  else
    Result:=nil;
  end;
end;


function TTLSKeyCredentials.Sign(aScheme: Word; const aData: TBytes): TBytes;

var
  lHash: TBytes;
  lEccHash: TEccHash;
  lSignature: TEccSignature;
  lEcc384Hash: TEcc384Hash;
  lSignature384: TEcc384Signature;
  lHashInfo: TRSAHashFuncInfo;

begin
  Result:=nil;
  if (FKeyType=tktECDSA) and (FEccCurve=tecP256) and (aScheme=TLSSigEcdsaSecp256r1Sha256) then
    begin
    lHash:=TTLS.Hash(thaSHA256,aData);
    Move(lHash[0],lEccHash[0],SizeOf(lEccHash));
    if EcdsaSign(FEccKey,lEccHash,lSignature) then
      Result:=TECDSA.SignatureToDER(lSignature);
    end
  else if (FKeyType=tktECDSA) and (FEccCurve=tecP384) and (aScheme=TLSSigEcdsaSecp384r1Sha384) then
    begin
    lHash:=TTLS.Hash(thaSHA384,aData);
    Move(lHash[0],lEcc384Hash[0],SizeOf(lEcc384Hash));
    if Ecdsa384Sign(FEcc384Key,lEcc384Hash,lSignature384) then
      Result:=TECDSA.SignatureToDER(lSignature384);
    end
  else if FKeyType=tktRSA then
    begin
    case aScheme of
      TLSSigRsaPssRsaeSha256: lHashInfo.UseSHA256;
      TLSSigRsaPssRsaeSha384: lHashInfo.UseSHA384;
      TLSSigRsaPssRsaeSha512: lHashInfo.UseSHA512;
    else
      Exit;
    end;
    SetLength(Result,FRSA.ModulusLen);
    if RSASSA_PSS_Sign(FRSA,PByte(aData),Length(aData),@lHashInfo,PByte(Result),RSA_PSS_SaltLen_HashLen)<=0 then
      Result:=nil;
    end;
end;


end.
