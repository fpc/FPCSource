{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS server credentials: certificate chain and EC P-256 or RSA private key loaded from PEM or DER.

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
  System.Classes, System.SysUtils, System.Hash.Utils, System.Hash.Tls.Kdf, System.Hash.Ecc, System.Hash.Ecdsa,
  System.Hash.Rsa, System.Hash.Pem, FpTls.Consts, FpTls.Types, FpTls.Der, FpTls.Server;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, fphashutils, fptlskdf, fpecc, fpecdsa, fprsa, fppem, FpTls.Consts, FpTls.Types, FpTls.Der,
  FpTls.Server;
{$ENDIF FPC_DOTTEDUNITS}

type
  ETLSCredentials = class(Exception);

  // Algorithm of the private key.
  TTLSKeyType = (tktNone, tktECDSA, tktRSA);

  // Certificate chain and private key of a server, loaded from PEM or DER data or files.
  TTLSKeyCredentials = class(TTLSServerCredentials)
  private
    FChain: TTLSCertificateChain;
    FKeyType: TTLSKeyType;
    FEccKey: TEccPrivateKey;
    FRSA: TRSA;
    FRSAModulus: TBytes;
    procedure ClearKey;
    procedure LoadECKey(var aKey: TDerReader; aCheckCurve: Boolean);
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
    // Replace the key with the unencrypted private key in aData: PEM or DER, PKCS#8, PKCS#1 (RSA) or SEC1 (EC).
    // ETLSCredentials for an encrypted, malformed or unsupported key; only the P-256 curve is supported.
    procedure LoadPrivateKey(const aData: TBytes);
    // LoadPrivateKey with the contents of aFileName.
    procedure LoadPrivateKeyFromFile(const aFileName: String);
    // ETLSCredentials when the chain or key is missing, or the key does not belong to the first certificate.
    procedure Validate;
    // The loaded chain.
    function CertificateChain: TTLSCertificateChain; override;
    // ecdsa_secp256r1_sha256 for an EC key; rsa_pss_rsae_sha256, _sha384 and _sha512 for an RSA key large enough.
    function SignatureSchemes: TTLSSignatureSchemes; override;
    // Signature of aData with aScheme; empty when aScheme does not fit the key or signing fails.
    function Sign(aScheme: Word; const aData: TBytes): TBytes; override;
    // Algorithm of the loaded key.
    property KeyType: TTLSKeyType read FKeyType;
  end;

// Contents of aFileName.
function TLSReadFileBytes(const aFileName: String): TBytes;
// True when aData starts, after white space, with a PEM boundary line.
function TLSIsPEM(const aData: TBytes): Boolean;

implementation

resourcestring
  SErrNoCertificate = 'No certificate found';
  SErrCertificateKeyBits = 'Certificate public key is not a whole number of bytes';
  SErrKeyFormat = 'Not a PKCS#8, PKCS#1 or SEC1 private key';
  SErrBadCertificate = 'Malformed certificate: %s';
  SErrNoKey = 'No private key found';
  SErrEncryptedKey = 'Encrypted private keys are not supported';
  SErrBadKey = 'Malformed private key: %s';
  SErrUnsupportedKey = 'Unsupported private key algorithm %s';
  SErrUnsupportedCurve = 'Unsupported EC curve %s: only P-256 (secp256r1) is supported';
  SErrUnsupportedCertKey = 'Unsupported certificate key algorithm %s';
  SErrKeyMismatch = 'The private key does not belong to the certificate';
  SErrNoChain = 'No certificate loaded';
  SErrNoPrivateKey = 'No private key loaded';

const
  PemBegin = '-----BEGIN ';
  PemBeginCertificate = '-----BEGIN CERTIFICATE-----';
  PemEndCertificate = '-----END CERTIFICATE-----';
  PemEncrypted = 'ENCRYPTED';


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
  RSAFree(FRSA);
  RSACreate(FRSA);
  FRSAModulus:=nil;
  FKeyType:=tktNone;
end;


procedure TTLSKeyCredentials.LoadCertificates(const aData: TBytes);

var
  lText, lBlock: AnsiString;
  lStart, lEnd, lCount: Integer;
  lChain: TTLSCertificateChain;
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
    lText:=BytesToText(aData);
    lStart:=Pos(PemBeginCertificate,lText);
    while lStart>0 do
      begin
      lEnd:=Pos(PemEndCertificate,lText,lStart);
      if lEnd=0 then
        Break;
      lBlock:=Copy(lText,lStart,lEnd+Length(PemEndCertificate)-lStart);
      lCert:=PemToDER(lBlock,PemBeginCertificate,PemEndCertificate);
      if Length(lCert)=0 then
        raise ETLSCredentials.CreateFmt(SErrBadCertificate,['PEM']);
      Add(lCert);
      lStart:=Pos(PemBeginCertificate,lText,lEnd);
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


procedure TTLSKeyCredentials.LoadECKey(var aKey: TDerReader; aCheckCurve: Boolean);

var
  lPrivate: TBytes;
  lParams, lCurve: TDerReader;
  lOID: String;

begin
  if aKey.ReadSmallInt<>1 then
    raise EDerError.Create(SErrKeyFormat);
  lPrivate:=DerStripZeros(aKey.Expect(DerOctetString).Bytes);
  try
    if Length(lPrivate)>ECC_BYTES then
      raise EDerError.Create(SErrKeyFormat);
    if aKey.Optional(DerContext,lParams) then
      begin
      lCurve:=lParams;
      lOID:=lCurve.ReadOID;
      if lOID<>OIDSecp256r1 then
        raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,[lOID]);
      end
    else if aCheckCurve then
      raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,['(none)']);
    FillChar(FEccKey,SizeOf(FEccKey),0);
    Move(lPrivate[0],FEccKey[ECC_BYTES-Length(lPrivate)],Length(lPrivate));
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

begin
  R.Init(aDER);
  lKey:=R.Expect(DerSequence);
  R.ExpectEnd;
  lProbe:=lKey;
  lVersion:=lProbe.ReadSmallInt;
  if (lVersion=1) and (lProbe.PeekTag=DerOctetString) then
    begin
    LoadECKey(lKey,True);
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
      if lCurve<>OIDSecp256r1 then
        raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,[lCurve]);
      lInner.Init(lKey.Expect(DerOctetString).Bytes);
      lInner:=lInner.Expect(DerSequence);
      LoadECKey(lInner,False);
      Exit;
      end;
    if lAlgorithm<>OIDRSAEncryption then
      raise ETLSCredentials.CreateFmt(SErrUnsupportedKey,[lAlgorithm]);
    end
  else if (lVersion<>0) or (lProbe.PeekTag<>DerInteger) then
    raise EDerError.Create(SErrKeyFormat);
  X509RsaPrivateKeyInitFromDER(lRSAKey,aDER);
  RSAInitFromX509PrivateKey(FRSA,lRSAKey);
  FRSAModulus:=DerStripZeros(lRSAKey.Modulus);
  FKeyType:=tktRSA;
end;


procedure TTLSKeyCredentials.LoadPrivateKey(const aData: TBytes);

var
  lText: AnsiString;
  lDER, lParams: TBytes;
  lType: TPrivateKeyType;

begin
  ClearKey;
  lDER:=nil;
  try
    if TLSIsPEM(aData) then
      begin
      lText:=BytesToText(aData);
      try
        if Pos(PemBegin+PemEncrypted,lText)>0 then
          raise ETLSCredentials.Create(SErrEncryptedKey);
        PemLoadPrivateKeyAsDER(lText,lDER,lParams,lType);
        if lType=pktNone then
          raise ETLSCredentials.Create(SErrNoKey);
      finally
        FillChar(lText[1],Length(lText),0);
      end;
      end
    else
      lDER:=Copy(aData);
    if Length(lDER)=0 then
      raise ETLSCredentials.Create(SErrNoKey);
    try
      LoadPrivateKeyDER(lDER);
    except
      on E: ETLSCredentials do
        raise;
      on E: Exception do
        begin
        ClearKey;
        raise ETLSCredentials.CreateFmt(SErrBadKey,[E.Message]);
        end;
    end;
  finally
    if Length(lDER)>0 then
      FillChar(lDER[0],Length(lDER),0);
  end;
end;


procedure TTLSKeyCredentials.LoadPrivateKeyFromFile(const aFileName: String);

var
  lData: TBytes;

begin
  lData:=TLSReadFileBytes(aFileName);
  try
    LoadPrivateKey(lData);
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
      if lParameter<>OIDSecp256r1 then
        raise ETLSCredentials.CreateFmt(SErrUnsupportedCurve,[lParameter]);
      EccPublicKeyFromPrivateKey(lOwnKey,FEccKey);
      if Length(lKey)=1+2*ECC_BYTES then
        lOK:=EccImportX963(PByteBuffer(PByte(lKey)),Length(lKey),lCertKey)
      else if Length(lKey)=SizeOf(lCertKey) then
        begin
        Move(lKey[0],lCertKey,SizeOf(lCertKey));
        lOK:=True;
        end;
      lOK:=lOK and ConstantTimeEqual(@lCertKey,@lOwnKey,SizeOf(lCertKey));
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
  lHashInfo: TRSAHashFuncInfo;

begin
  Result:=nil;
  if (FKeyType=tktECDSA) and (aScheme=TLSSigEcdsaSecp256r1Sha256) then
    begin
    lHash:=TTLS.Hash(thaSHA256,aData);
    Move(lHash[0],lEccHash[0],SizeOf(lEccHash));
    if EcdsaSign(FEccKey,lEccHash,lSignature) then
      Result:=TECDSA.SignatureToDER(lSignature);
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
