{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    X.509 certificate parsing, path validation and host name matching of FpTls.X509Verify.
}
unit utlsx509verify;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fpecc, fpecdsa, fptlskdf, fppem, FpTls.Consts, FpTls.Types, FpTls.Der,
  FpTls.Signatures, FpTls.Server, FpTls.Client, FpTls.Credentials, FpTls.X509Verify, utlscredentials;

type
  // EC P-256 key pair and subject name of a test certificate.
  TTestKey = class
  private
    FPublic: TEccPublicKey;
    FPrivate: TEccPrivateKey;
    FPoint: TBytes;
    FName: TBytes;
    FKeyId: TBytes;
  public
    // New key pair for the subject with common name aCommonName.
    constructor Create(const aCommonName: String);
    // DER SubjectPublicKeyInfo.
    function PublicKeyInfo: TBytes;
    // DER ECDSA signature of aData with SHA-256.
    function Sign(const aData: TBytes): TBytes;
    // Unencrypted PKCS#8 DER private key.
    function PrivateKeyPKCS8: TBytes;
    // DER subject name.
    property Name: TBytes read FName;
    // Key identifier.
    property KeyId: TBytes read FKeyId;
  end;

  { TTestTLSX509Verify }

  TTestTLSX509Verify = class(TTestCase)
  private
    FRoot: TTestKey;
    FInter: TTestKey;
    FLeaf: TTestKey;
    FRootCert: TBytes;
    FInterCert: TBytes;
    FLeafCert: TBytes;
    FVerifier: TTLSX509Verifier;
    function MakeCert(aSubject, aIssuer: TTestKey; const aExtensions: array of TBytes; aNotBefore: TDateTime = 0;
      aNotAfter: TDateTime = 0; const aAlgorithm: TBytes = nil): TBytes;
    function LeafCert(const aNames: array of String; const aExtra: array of TBytes): TBytes;
    procedure Verify(const aChain: array of TBytes; const aHost: String = 'www.example.com');
    procedure ExpectReject(const aChain: array of TBytes; aAlert: Byte; const aMessage: String;
      const aHost: String = 'www.example.com');
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestParseFields;
    procedure TestParseMalformed;
    procedure TestParseMutations;
    procedure TestDuplicateExtension;
    procedure TestAlgorithmMismatch;
    procedure TestSignatureAlgorithms;
    procedure TestValidChain;
    procedure TestChainWithRoot;
    procedure TestChainOutOfOrder;
    procedure TestUnknownCA;
    procedure TestMissingIntermediate;
    procedure TestTamperedLeaf;
    procedure TestExpiredLeaf;
    procedure TestNotYetValid;
    procedure TestExpiredIntermediate;
    procedure TestIntermediateNotCA;
    procedure TestIntermediateWithoutBasicConstraints;
    procedure TestIntermediateWithoutCertSign;
    procedure TestPathLength;
    procedure TestLeafClientAuthOnly;
    procedure TestLeafWithoutDigitalSignature;
    procedure TestUnknownCriticalExtension;
    procedure TestUnknownNonCriticalExtension;
    procedure TestTrustedLeaf;
    procedure TestTrustedIntermediate;
    procedure TestMaxIntermediates;
    procedure TestHostNameMatching;
    procedure TestWildcardMatching;
    procedure TestIPAddressMatching;
    procedure TestCommonNameFallback;
    procedure TestHostNameMismatch;
    procedure TestNameConstraintsDNS;
    procedure TestNameConstraintsIP;
    procedure TestRSAPKCS1SelfSigned;
    procedure TestRSAPSSChain;
    procedure TestTrustStore;
    procedure TestTrustStoreDirectory;
    procedure TestSystemTrustStore;
    procedure TestClientHandshake;
    procedure TestClientHandshakeWrongHost;
  end;

implementation

const
  KeyUsageDigitalSignature = $80;
  KeyUsageCertSign = $06;

  PSSRootCert =
    '-----BEGIN CERTIFICATE-----'#10+
    'MIIDbzCCAiOgAwIBAgIUBmS0YGjDxqYpYdx39yOyVTiecsQwQQYJKoZIhvcNAQEK'#10+
    'MDSgDzANBglghkgBZQMEAgEFAKEcMBoGCSqGSIb3DQEBCDANBglghkgBZQMEAgEF'#10+
    'AKIDAgEgMBMxETAPBgNVBAMMCFBTUyBSb290MB4XDTI2MTIxNDEyMTQyMFoXDTM2'#10+
    'MTIxMTEyMTQyMFowEzERMA8GA1UEAwwIUFNTIFJvb3QwggEiMA0GCSqGSIb3DQEB'#10+
    'AQUAA4IBDwAwggEKAoIBAQCT6CconwkSDN0m8n5VzapjzT8BASMxtb2puz1GU7s9'#10+
    'iwAtj501fBiU7K1gBBQE4XePxXRBvQ6csy6MNkm40IDho8hr39DZmNeGiCttG91T'#10+
    'CfIz7AdFjK52teF10w/YfMV9leLOJOs3rgam0QbhbWF/8ceYC7kOnbd/KAKV0pPn'#10+
    'HNag/WaIZXjPNLpUUH8Yw/bxSuvHMnaplZj8BsRDvVafAE7dlGdZFPeciiUqbxvu'#10+
    '5WiTjtGECwBxwvDq4r0X9JWHbUnwZfylxOJE8YXXSW2EVhj9hFB3K1Wv4qLXuAax'#10+
    'UP7Xp6iVV9QNa4TZgLxVFeiorJAlzDHpynd3ci3C5RHzAgMBAAGjUzBRMB0GA1Ud'#10+
    'DgQWBBSO3AZM3WO1WCqz9UDvpbg07Vl9pTAfBgNVHSMEGDAWgBSO3AZM3WO1WCqz'#10+
    '9UDvpbg07Vl9pTAPBgNVHRMBAf8EBTADAQH/MEEGCSqGSIb3DQEBCjA0oA8wDQYJ'#10+
    'YIZIAWUDBAIBBQChHDAaBgkqhkiG9w0BAQgwDQYJYIZIAWUDBAIBBQCiAwIBIAOC'#10+
    'AQEAGXweCNgSBgDeMhjSrHFPrdcK4smNke7TMzO3aaIYxRJOHaeGUTTWZwLD4dIc'#10+
    'i3ontrf2AzDmCnZQw64nhqwmLi0X1fSF908Q0EPCaSBHfJxxsLbsDQwOiEGkqWoC'#10+
    'c2q71yTZwLnXBprInz6UULDL4zx2PK4PV4KgMK0NBeTZL9Cli3CCVtJhIr3GJbB2'#10+
    '0qyG1eCkFv3LJQ2mha2xmaSgEWePHjvjX01IKyT3LtbEs8t+qeiCbPIfsNRMYaw6'#10+
    '2HpkvzvxostF7nfk6q8eYv/4tRxF6SqSyqbGfQcvn0PFlkfe0Y/TKqI/UUgGmr1A'#10+
    'jbyoRfAtQ3t0dB8dxKHOXMp5kg=='#10+
    '-----END CERTIFICATE-----';

  PSSLeafCert =
    '-----BEGIN CERTIFICATE-----'#10+
    'MIIC4zCCAZegAwIBAgIUP7VuN2JsoC8MpiTfn3yAhBOtOZUwQQYJKoZIhvcNAQEK'#10+
    'MDSgDzANBglghkgBZQMEAgEFAKEcMBoGCSqGSIb3DQEBCDANBglghkgBZQMEAgEF'#10+
    'AKIDAgEgMBMxETAPBgNVBAMMCFBTUyBSb290MB4XDTI2MTIxNDEyMTQyMFoXDTM2'#10+
    'MTIxMTEyMTQyMFowFjEUMBIGA1UEAwwLcHNzLmV4YW1wbGUwWTATBgcqhkjOPQIB'#10+
    'BggqhkjOPQMBBwNCAASll/jlb8G5ympYP8RCoRDvWOYoJBenkR2CywAQABxlX+St'#10+
    'q1Qn1EmaQE2k2x/sJ9wF1nHLzSUSTbUmAYVzmPtIo4GOMIGLMAwGA1UdEwEB/wQC'#10+
    'MAAwDgYDVR0PAQH/BAQDAgeAMBMGA1UdJQQMMAoGCCsGAQUFBwMBMBYGA1UdEQQP'#10+
    'MA2CC3Bzcy5leGFtcGxlMB0GA1UdDgQWBBRWJ0ymsXtGN3y2PCYS/VPSH91/ODAf'#10+
    'BgNVHSMEGDAWgBSO3AZM3WO1WCqz9UDvpbg07Vl9pTBBBgkqhkiG9w0BAQowNKAP'#10+
    'MA0GCWCGSAFlAwQCAQUAoRwwGgYJKoZIhvcNAQEIMA0GCWCGSAFlAwQCAQUAogMC'#10+
    'ASADggEBABipbTQCPDf5TF3FRmBLwh7LeO0oiu/ZtrzenxKJmkj2qsTyIz3HJqo7'#10+
    'sr1oHE1G55TSTLbL3xghy8R7i8/hdcnc6p6ZxHoJc+aq+jd34gIMM6DHV85sZ7oL'#10+
    'kajm0f5MusZ6rsd0RHrgWojj7v1JO62Y5lVkl11G/uz8QKc8d23FUvRpFU/meqlk'#10+
    'nA0byYLt8Pg15Snu0HYA/Soqqu1Z2Rm9Zee2oEKvz9ZtKCegp7ESVDFXbSk0DTwt'#10+
    'cW8tFl1XSaodMFRdazcE/As8xd/OXKuZ6M4sBURYRYNANBkmFukeTHp31DgPvdYi'#10+
    's5VmKV9d/WltXxlBq0KDhxBgrItDmdg='#10+
    '-----END CERTIFICATE-----';

var
  NextSerial: Integer = 1000;


// DER of the single PEM certificate aPEM.
function PemCert(const aPEM: AnsiString): TBytes;

begin
  Result:=PemLoadCertificates(aPEM)[0];
end;


// Write aData to the file aFileName.
procedure WriteBytesFile(const aFileName: String; const aData: TBytes);

var
  lStream: TFileStream;

begin
  lStream:=TFileStream.Create(aFileName,fmCreate);
  try
    if Length(aData)>0 then
      lStream.WriteBuffer(aData[0],Length(aData));
  finally
    lStream.Free;
  end;
end;


// Extension aOID with value aValue, marked critical when aCritical.
function Ext(const aOID: String; aCritical: Boolean; const aValue: TBytes): TBytes;

begin
  if aCritical then
    Result:=DerSeq([DerEncodeOID(aOID),DerEncode(DerBoolean,[$FF]),DerEncode(DerOctetString,aValue)])
  else
    Result:=DerSeq([DerEncodeOID(aOID),DerEncode(DerOctetString,aValue)]);
end;


// basicConstraints of a CA with path length constraint aPathLength, none when negative.
function ExtCA(aPathLength: Integer = -1): TBytes;

begin
  if aPathLength>=0 then
    Result:=Ext(OIDBasicConstraints,True,DerSeq([DerEncode(DerBoolean,[$FF]),DerSmallInt(aPathLength)]))
  else
    Result:=Ext(OIDBasicConstraints,True,DerSeq([DerEncode(DerBoolean,[$FF])]));
end;


// keyUsage with the first byte of bits aBits.
function ExtKeyUsage(aBits: Byte): TBytes;

begin
  Result:=Ext(OIDKeyUsage,True,DerEncode(DerBitString,[0,aBits]));
end;


// extKeyUsage with the purposes aOIDs.
function ExtEKU(const aOIDs: array of String): TBytes;

var
  lList: TBytes;
  lOID: String;

begin
  lList:=nil;
  for lOID in aOIDs do
    lList:=Concat(lList,DerEncodeOID(lOID));
  Result:=Ext(OIDExtKeyUsage,False,DerEncode(DerSequence,lList));
end;


// subjectAltName with the DNS names or IP addresses aNames.
function ExtSAN(const aNames: array of String): TBytes;

var
  lList, lAddress: TBytes;
  lName: String;

begin
  lList:=nil;
  for lName in aNames do
    begin
    lAddress:=TLSParseIPAddress(lName);
    if Length(lAddress)>0 then
      lList:=Concat(lList,DerEncode(DerContextPrimitive+7,lAddress))
    else
      lList:=Concat(lList,DerString(DerContextPrimitive+2,lName));
    end;
  Result:=Ext(OIDSubjectAltName,False,DerEncode(DerSequence,lList));
end;


// GeneralSubtrees of the DNS names, or addresses with a mask written as address/mask, in aNames.
function Subtrees(const aNames: array of String): TBytes;

var
  lName: String;
  lSlash: Integer;

begin
  Result:=nil;
  for lName in aNames do
    begin
    lSlash:=Pos('/',lName);
    if lSlash>0 then
      Result:=Concat(Result,DerSeq([DerEncode(DerContextPrimitive+7,Concat(TLSParseIPAddress(Copy(lName,1,lSlash-1)),
        TLSParseIPAddress(Copy(lName,lSlash+1,MaxInt))))]))
    else
      Result:=Concat(Result,DerSeq([DerString(DerContextPrimitive+2,lName)]));
    end;
end;


// nameConstraints with permitted subtrees aPermitted and excluded subtrees aExcluded.
function ExtNameConstraints(const aPermitted, aExcluded: array of String): TBytes;

var
  lValue: TBytes;

begin
  lValue:=nil;
  if Length(aPermitted)>0 then
    lValue:=DerEncode(DerContext,Subtrees(aPermitted));
  if Length(aExcluded)>0 then
    lValue:=Concat(lValue,DerEncode(DerContext+1,Subtrees(aExcluded)));
  Result:=Ext(OIDNameConstraints,True,DerEncode(DerSequence,lValue));
end;


// Current UTC time.
function NowUTC: TDateTime;

begin
  Result:=LocalTimeToUniversal(Now);
end;


{ TTestKey }

constructor TTestKey.Create(const aCommonName: String);

begin
  if not EccMakeKey(FPublic,FPrivate) then
    raise Exception.Create('EC key generation failed');
  FPoint:=nil;
  SetLength(FPoint,1+2*ECC_BYTES);
  if not EccExportX963(FPublic,PByteBuffer(PByte(FPoint)),Length(FPoint)) then
    raise Exception.Create('EC key export failed');
  FName:=DerSeq([DerConstructed(DerSet,[DerSeq([DerEncodeOID(OIDCommonName),
    DerString(DerUTF8String,aCommonName)])])]);
  FKeyId:=Copy(TTLS.Hash(thaSHA256,FPoint),0,20);
end;


function TTestKey.PublicKeyInfo: TBytes;

begin
  Result:=DerSeq([DerSeq([DerEncodeOID(OIDECPublicKey),DerEncodeOID(OIDSecp256r1)]),DerBits(FPoint)]);
end;


function TTestKey.Sign(const aData: TBytes): TBytes;

var
  lHash: TBytes;
  lEccHash: TEccHash;
  lSignature: TEccSignature;

begin
  lHash:=TTLS.Hash(thaSHA256,aData);
  Move(lHash[0],lEccHash[0],SizeOf(lEccHash));
  if not EcdsaSign(FPrivate,lEccHash,lSignature) then
    raise Exception.Create('Signing failed');
  Result:=TECDSA.SignatureToDER(lSignature);
end;


function TTestKey.PrivateKeyPKCS8: TBytes;

var
  lKey: TBytes;

begin
  lKey:=nil;
  SetLength(lKey,SizeOf(FPrivate));
  Move(FPrivate[0],lKey[0],SizeOf(FPrivate));
  Result:=DerSeq([DerSmallInt(0),DerSeq([DerEncodeOID(OIDECPublicKey),DerEncodeOID(OIDSecp256r1)]),
    DerEncode(DerOctetString,DerSeq([DerSmallInt(1),DerEncode(DerOctetString,lKey),
    DerConstructed(DerContext+1,[DerBits(FPoint)])]))]);
end;


{ TTestTLSX509Verify }

function TTestTLSX509Verify.MakeCert(aSubject, aIssuer: TTestKey; const aExtensions: array of TBytes;
  aNotBefore: TDateTime; aNotAfter: TDateTime; const aAlgorithm: TBytes): TBytes;

var
  lAlgorithm, lExtensions, lTBS: TBytes;
  lExt: TBytes;

begin
  if aNotBefore=0 then
    aNotBefore:=NowUTC-1;
  if aNotAfter=0 then
    aNotAfter:=NowUTC+30;
  lAlgorithm:=aAlgorithm;
  if lAlgorithm=nil then
    lAlgorithm:=DerSeq([DerEncodeOID(OIDECDSAWithSHA256)]);
  lExtensions:=Concat(Ext(OIDSubjectKeyIdentifier,False,DerEncode(DerOctetString,aSubject.KeyId)),
    Ext(OIDAuthorityKeyIdentifier,False,DerSeq([DerEncode(DerContextPrimitive,aIssuer.KeyId)])));
  for lExt in aExtensions do
    lExtensions:=Concat(lExtensions,lExt);
  Inc(NextSerial);
  lTBS:=DerSeq([DerConstructed(DerContext,[DerSmallInt(2)]),DerSmallInt(NextSerial),lAlgorithm,aIssuer.Name,
    DerSeq([DerTime(aNotBefore),DerTime(aNotAfter)]),aSubject.Name,aSubject.PublicKeyInfo,
    DerConstructed(DerContext+3,[DerEncode(DerSequence,lExtensions)])]);
  Result:=DerSeq([lTBS,lAlgorithm,DerBits(aIssuer.Sign(lTBS))]);
end;


function TTestTLSX509Verify.LeafCert(const aNames: array of String; const aExtra: array of TBytes): TBytes;

var
  lExtensions: array of TBytes;
  I: Integer;

begin
  lExtensions:=nil;
  SetLength(lExtensions,2+Length(aExtra));
  lExtensions[0]:=ExtSAN(aNames);
  lExtensions[1]:=ExtEKU([OIDServerAuth]);
  for I:=0 to Length(aExtra)-1 do
    lExtensions[2+I]:=aExtra[I];
  Result:=MakeCert(FLeaf,FInter,lExtensions);
end;


procedure TTestTLSX509Verify.SetUp;

begin
  FRoot:=TTestKey.Create('Test Root');
  FInter:=TTestKey.Create('Test Intermediate');
  FLeaf:=TTestKey.Create('www.example.com');
  FRootCert:=MakeCert(FRoot,FRoot,[ExtCA,ExtKeyUsage(KeyUsageCertSign)]);
  FInterCert:=MakeCert(FInter,FRoot,[ExtCA(0),ExtKeyUsage(KeyUsageCertSign)]);
  FLeafCert:=MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com','example.com']),ExtEKU([OIDServerAuth]),
    ExtKeyUsage(KeyUsageDigitalSignature)]);
  FVerifier:=TTLSX509Verifier.Create;
  FVerifier.TrustStore.AddCertificate(FRootCert);
end;


procedure TTestTLSX509Verify.TearDown;

begin
  FreeAndNil(FVerifier);
  FreeAndNil(FLeaf);
  FreeAndNil(FInter);
  FreeAndNil(FRoot);
end;


procedure TTestTLSX509Verify.Verify(const aChain: array of TBytes; const aHost: String);

var
  lChain: TTLSCertificateChain;
  I: Integer;

begin
  lChain:=nil;
  SetLength(lChain,Length(aChain));
  for I:=0 to Length(aChain)-1 do
    lChain[I]:=aChain[I];
  FVerifier.VerifyChain(lChain,aHost);
end;


procedure TTestTLSX509Verify.ExpectReject(const aChain: array of TBytes; aAlert: Byte; const aMessage: String;
  const aHost: String);

var
  lAlert: Integer;
  lError: String;

begin
  lAlert:=-1;
  lError:='';
  try
    Verify(aChain,aHost);
  except
    on E: ETLSError do
      begin
      lAlert:=E.Alert;
      lError:=E.Message;
      end;
  end;
  AssertTrue(aMessage+': rejected',lAlert>=0);
  AssertEquals(aMessage+': alert ('+lError+')',TLSAlertName(aAlert),TLSAlertName(lAlert));
end;


procedure TTestTLSX509Verify.TestParseFields;

var
  lCert, lRoot: TTLSCertificate;

begin
  lCert:=TTLSCertificate.Create(FLeafCert);
  try
    AssertEquals('Version',3,lCert.Version);
    AssertEquals('Common name','www.example.com',lCert.DisplayName);
    AssertEquals('DNS names',2,Length(lCert.DNSNames));
    AssertEquals('Second DNS name','example.com',lCert.DNSNames[1]);
    AssertTrue('Has key usage',lCert.HasKeyUsage);
    AssertTrue('Digital signature',lCert.KeyUsage=[tkuDigitalSignature]);
    AssertTrue('Has extKeyUsage',lCert.HasExtKeyUsage);
    AssertTrue('Server authentication',lCert.AllowsServerAuth);
    AssertFalse('Not a CA',lCert.IsCA);
    AssertEquals('No path length',-1,lCert.PathLength);
    AssertTrue('Subject key id',TLSSameBytes(FLeaf.KeyId,lCert.SubjectKeyId));
    AssertTrue('Authority key id',TLSSameBytes(FInter.KeyId,lCert.AuthorityKeyId));
    AssertTrue('Issuer name',TLSSameBytes(FInter.Name,lCert.Issuer));
    AssertTrue('EC P-256 key',lCert.PublicKey.KeyType=tpkEcP256);
    AssertTrue('Valid now',lCert.ValidAt(NowUTC));
    AssertFalse('Not valid in 60 days',lCert.ValidAt(NowUTC+60));
    AssertFalse('Not self-issued',lCert.IsSelfIssued);
  finally
    lCert.Free;
  end;
  lRoot:=TTLSCertificate.Create(FRootCert);
  lCert:=TTLSCertificate.Create(FInterCert);
  try
    AssertTrue('Intermediate is a CA',lCert.IsCA);
    AssertEquals('Intermediate path length',0,lCert.PathLength);
    AssertTrue('Intermediate key usage',lCert.KeyUsage=[tkuKeyCertSign,tkuCRLSign]);
    AssertFalse('No extKeyUsage',lCert.HasExtKeyUsage);
    AssertTrue('Root can issue the intermediate',lRoot.CanIssue(lCert));
    AssertTrue('Signed by the root key',lCert.CheckSignature(lRoot));
    AssertFalse('Not signed by its own key',lCert.CheckSignature(lCert));
    AssertTrue('Root is self-issued',lRoot.IsSelfIssued);
  finally
    lCert.Free;
    lRoot.Free;
  end;
end;


procedure TTestTLSX509Verify.TestParseMalformed;

var
  lData: TBytes;
  lRaised: Boolean;

begin
  lData:=Copy(FLeafCert,0,Length(FLeafCert)-10);
  lRaised:=False;
  try
    TTLSCertificate.Create(lData).Free;
  except
    on E: ETLSError do
      lRaised:=E.Alert=TLSAlertBadCertificate;
  end;
  AssertTrue('Truncated certificate raises bad_certificate',lRaised);
  ExpectReject([lData],TLSAlertBadCertificate,'Truncated server certificate');
  ExpectReject([FLeafCert,TBytes.Create($30,$00)],TLSAlertBadCertificate,'Empty intermediate');
  ExpectReject([],TLSAlertBadCertificate,'Empty chain');
end;


procedure TTestTLSX509Verify.TestParseMutations;

var
  lData: TBytes;
  I, lPos: Integer;

begin
  RandSeed:=4711;
  for I:=1 to 3000 do
    begin
    lData:=Copy(FLeafCert);
    lPos:=Random(Length(lData));
    lData[lPos]:=Random(256);
    if I mod 3=0 then
      lData:=Copy(lData,0,Random(Length(lData)+1));
    try
      TTLSCertificate.Create(lData).Free;
    except
      on E: ETLSError do
        ;
      on E: Exception do
        Fail(Format('Mutation %d at %d raised %s: %s',[I,lPos,E.ClassName,E.Message]));
    end;
    end;
end;


procedure TTestTLSX509Verify.TestDuplicateExtension;

begin
  ExpectReject([LeafCert(['www.example.com'],[ExtEKU([OIDServerAuth])]),FInterCert],TLSAlertBadCertificate,
    'Duplicate extKeyUsage');
end;


procedure TTestTLSX509Verify.TestAlgorithmMismatch;

var
  lData: TBytes;
  lPos: Integer;

begin
  lData:=Copy(FLeafCert);
  // Last ecdsa-with-SHA256 OID: the outer signatureAlgorithm, changed to ecdsa-with-SHA384.
  lPos:=Length(lData)-1;
  while not ((lData[lPos]=$02) and (lData[lPos-1]=$03) and (lData[lPos-2]=$04) and (lData[lPos-3]=$3D)) do
    Dec(lPos);
  lData[lPos]:=$03;
  ExpectReject([lData,FInterCert],TLSAlertBadCertificate,'Signature algorithm differs from the TBSCertificate');
end;


procedure TTestTLSX509Verify.TestSignatureAlgorithms;

var
  lHash: TTLSSignatureHash;
  lPadding: TTLSSignaturePadding;

  function Alg(const aOID: String; aNull: Boolean): TBytes;

  begin
    if aNull then
      Result:=DerSeq([DerEncodeOID(aOID),DerEncode(DerNull,nil)])
    else
      Result:=DerSeq([DerEncodeOID(aOID)]);
  end;

begin
  AssertTrue('sha256WithRSAEncryption',TLSCertificateSignatureAlgorithm(Alg(OIDSha256WithRSA,True),lHash,lPadding)
    and (lHash=tshSHA256) and (lPadding=tspPKCS1));
  AssertTrue('sha512WithRSAEncryption without NULL',TLSCertificateSignatureAlgorithm(Alg(OIDSha512WithRSA,False),
    lHash,lPadding) and (lHash=tshSHA512));
  AssertTrue('ecdsa-with-SHA384',TLSCertificateSignatureAlgorithm(Alg(OIDECDSAWithSHA384,False),lHash,lPadding)
    and (lHash=tshSHA384) and (lPadding=tspECDSA));
  AssertFalse('ecdsa-with-SHA256 with NULL',TLSCertificateSignatureAlgorithm(Alg(OIDECDSAWithSHA256,True),lHash,
    lPadding));
  AssertFalse('sha1WithRSAEncryption',TLSCertificateSignatureAlgorithm(Alg('1.2.840.113549.1.1.5',True),lHash,
    lPadding));
  AssertFalse('ecdsa-with-SHA1',TLSCertificateSignatureAlgorithm(Alg('1.2.840.10045.4.1',False),lHash,lPadding));
  AssertFalse('Ed25519',TLSCertificateSignatureAlgorithm(Alg('1.3.101.112',False),lHash,lPadding));
  AssertFalse('RSASSA-PSS with default parameters',TLSCertificateSignatureAlgorithm(
    DerSeq([DerEncodeOID(OIDRSASSAPSS),DerSeq([])]),lHash,lPadding));
  AssertFalse('Garbage',TLSCertificateSignatureAlgorithm(TBytes.Create(1,2,3),lHash,lPadding));
end;


procedure TTestTLSX509Verify.TestValidChain;

begin
  Verify([FLeafCert,FInterCert]);
end;


procedure TTestTLSX509Verify.TestChainWithRoot;

begin
  Verify([FLeafCert,FInterCert,FRootCert]);
end;


procedure TTestTLSX509Verify.TestChainOutOfOrder;

var
  lOther: TTestKey;

begin
  lOther:=TTestKey.Create('Unrelated');
  try
    Verify([FLeafCert,FRootCert,MakeCert(lOther,lOther,[ExtCA]),FInterCert]);
  finally
    lOther.Free;
  end;
end;


procedure TTestTLSX509Verify.TestUnknownCA;

begin
  FVerifier.TrustStore.Clear;
  ExpectReject([FLeafCert,FInterCert,FRootCert],TLSAlertUnknownCA,'Root not trusted');
end;


procedure TTestTLSX509Verify.TestMissingIntermediate;

begin
  ExpectReject([FLeafCert],TLSAlertUnknownCA,'Intermediate not sent');
end;


procedure TTestTLSX509Verify.TestTamperedLeaf;

var
  lData: TBytes;

begin
  lData:=Copy(FLeafCert);
  lData[Length(lData)-3]:=lData[Length(lData)-3] xor 1;
  ExpectReject([lData,FInterCert],TLSAlertUnknownCA,'Leaf signature does not verify');
end;


procedure TTestTLSX509Verify.TestExpiredLeaf;

begin
  ExpectReject([MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com'])],NowUTC-30,NowUTC-0.5),FInterCert],
    TLSAlertCertificateExpired,'Expired leaf');
  FVerifier.VerificationTime:=NowUTC-0.75;
  Verify([MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com'])],NowUTC-30,NowUTC-0.5),FInterCert]);
end;


procedure TTestTLSX509Verify.TestNotYetValid;

begin
  ExpectReject([MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com'])],NowUTC+1,NowUTC+30),FInterCert],
    TLSAlertCertificateExpired,'Leaf not yet valid');
end;


procedure TTestTLSX509Verify.TestExpiredIntermediate;

begin
  ExpectReject([FLeafCert,MakeCert(FInter,FRoot,[ExtCA],NowUTC-30,NowUTC-1)],TLSAlertCertificateExpired,
    'Expired intermediate');
end;


procedure TTestTLSX509Verify.TestIntermediateNotCA;

begin
  ExpectReject([FLeafCert,MakeCert(FInter,FRoot,[Ext(OIDBasicConstraints,True,DerSeq([]))])],
    TLSAlertBadCertificate,'Intermediate with cA false');
end;


procedure TTestTLSX509Verify.TestIntermediateWithoutBasicConstraints;

begin
  ExpectReject([FLeafCert,MakeCert(FInter,FRoot,[ExtKeyUsage(KeyUsageCertSign)])],TLSAlertBadCertificate,
    'Intermediate without basicConstraints');
end;


procedure TTestTLSX509Verify.TestIntermediateWithoutCertSign;

begin
  ExpectReject([FLeafCert,MakeCert(FInter,FRoot,[ExtCA,ExtKeyUsage(KeyUsageDigitalSignature)])],
    TLSAlertBadCertificate,'Intermediate without keyCertSign');
end;


procedure TTestTLSX509Verify.TestPathLength;

var
  lSecond: TTestKey;
  lSecondCert, lLeaf: TBytes;

begin
  lSecond:=TTestKey.Create('Second Intermediate');
  try
    lSecondCert:=MakeCert(lSecond,FInter,[ExtCA]);
    lLeaf:=MakeCert(FLeaf,lSecond,[ExtSAN(['www.example.com'])]);
    ExpectReject([lLeaf,lSecondCert,FInterCert],TLSAlertBadCertificate,'Path length 0 with two intermediates');
    Verify([lLeaf,lSecondCert,MakeCert(FInter,FRoot,[ExtCA(1)])]);
    FVerifier.TrustStore.Clear;
    FVerifier.TrustStore.AddCertificate(MakeCert(FRoot,FRoot,[ExtCA(0)]));
    ExpectReject([lLeaf,lSecondCert,MakeCert(FInter,FRoot,[ExtCA(1)])],TLSAlertBadCertificate,
      'Path length 0 of the trust anchor');
  finally
    lSecond.Free;
  end;
end;


procedure TTestTLSX509Verify.TestLeafClientAuthOnly;

begin
  ExpectReject([MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com']),ExtEKU([OIDClientAuth])]),FInterCert],
    TLSAlertBadCertificate,'Leaf for client authentication only');
  Verify([MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com']),ExtEKU([OIDClientAuth,OIDAnyExtendedKeyUsage])]),
    FInterCert]);
  ExpectReject([FLeafCert,MakeCert(FInter,FRoot,[ExtCA,ExtEKU([OIDClientAuth])])],TLSAlertBadCertificate,
    'Intermediate for client authentication only');
end;


procedure TTestTLSX509Verify.TestLeafWithoutDigitalSignature;

begin
  ExpectReject([MakeCert(FLeaf,FInter,[ExtSAN(['www.example.com']),ExtKeyUsage($20)]),FInterCert],
    TLSAlertBadCertificate,'Leaf with keyEncipherment only');
end;


procedure TTestTLSX509Verify.TestUnknownCriticalExtension;

begin
  ExpectReject([LeafCert(['www.example.com'],[Ext('1.2.3.4',True,DerSeq([]))]),FInterCert],
    TLSAlertUnsupportedCertificate,'Unknown critical extension');
end;


procedure TTestTLSX509Verify.TestUnknownNonCriticalExtension;

begin
  Verify([LeafCert(['www.example.com'],[Ext('1.2.3.4',False,DerSeq([])),
    Ext(OIDCertificatePolicies,True,DerSeq([DerSeq([DerEncodeOID('2.23.140.1.2.1')])]))]),FInterCert]);
end;


procedure TTestTLSX509Verify.TestTrustedLeaf;

var
  lSelf: TBytes;

begin
  lSelf:=MakeCert(FLeaf,FLeaf,[ExtSAN(['www.example.com'])]);
  ExpectReject([lSelf],TLSAlertUnknownCA,'Untrusted self-signed certificate');
  FVerifier.TrustStore.AddCertificate(lSelf);
  Verify([lSelf]);
  FVerifier.TrustStore.Clear;
  lSelf:=MakeCert(FLeaf,FLeaf,[ExtSAN(['www.example.com'])],NowUTC-30,NowUTC-1);
  FVerifier.TrustStore.AddCertificate(lSelf);
  ExpectReject([lSelf],TLSAlertCertificateExpired,'Expired trusted certificate');
end;


procedure TTestTLSX509Verify.TestTrustedIntermediate;

begin
  FVerifier.TrustStore.Clear;
  FVerifier.TrustStore.AddCertificate(FInterCert);
  Verify([FLeafCert]);
  Verify([FLeafCert,FInterCert]);
end;


procedure TTestTLSX509Verify.TestMaxIntermediates;

var
  lSecond: TTestKey;
  lSecondCert, lLeaf, lInter: TBytes;

begin
  lSecond:=TTestKey.Create('Second Intermediate');
  try
    lInter:=MakeCert(FInter,FRoot,[ExtCA]);
    lSecondCert:=MakeCert(lSecond,FInter,[ExtCA]);
    lLeaf:=MakeCert(FLeaf,lSecond,[ExtSAN(['www.example.com'])]);
    Verify([lLeaf,lSecondCert,lInter]);
    FVerifier.MaxIntermediates:=1;
    ExpectReject([lLeaf,lSecondCert,lInter],TLSAlertUnknownCA,'Two intermediates, one allowed');
  finally
    lSecond.Free;
  end;
end;


procedure TTestTLSX509Verify.TestHostNameMatching;

begin
  Verify([FLeafCert,FInterCert],'www.example.com');
  Verify([FLeafCert,FInterCert],'WWW.Example.COM');
  Verify([FLeafCert,FInterCert],'www.example.com.');
  Verify([FLeafCert,FInterCert],'example.com');
  ExpectReject([FLeafCert,FInterCert],TLSAlertBadCertificate,'Other host','mail.example.com');
  ExpectReject([FLeafCert,FInterCert],TLSAlertBadCertificate,'Suffix host','www.example.com.evil');
  ExpectReject([FLeafCert,FInterCert],TLSAlertBadCertificate,'Empty host','');
  FVerifier.CheckHostName:=False;
  Verify([FLeafCert,FInterCert],'mail.example.com');
end;


procedure TTestTLSX509Verify.TestWildcardMatching;

begin
  AssertTrue('Wildcard label',TLSMatchDNSName('*.example.com','www.example.com'));
  AssertFalse('Wildcard does not match the parent',TLSMatchDNSName('*.example.com','example.com'));
  AssertFalse('Wildcard matches one label',TLSMatchDNSName('*.example.com','a.b.example.com'));
  AssertFalse('Wildcard with one label after it',TLSMatchDNSName('*.com','example.com'));
  AssertFalse('Partial wildcard',TLSMatchDNSName('w*.example.com','www.example.com'));
  AssertFalse('Wildcard not left-most',TLSMatchDNSName('www.*.com','www.example.com'));
  AssertFalse('Two wildcards',TLSMatchDNSName('*.*.example.com','a.b.example.com'));
  AssertFalse('Empty left-most label',TLSMatchDNSName('*.example.com','.example.com'));
  Verify([LeafCert(['*.example.com'],[]),FInterCert],'shop.example.com');
end;


procedure TTestTLSX509Verify.TestIPAddressMatching;

var
  lLeaf: TBytes;

begin
  lLeaf:=LeafCert(['192.0.2.1','2001:db8::1','198.51.100.7.example'],[]);
  Verify([lLeaf,FInterCert],'192.0.2.1');
  Verify([lLeaf,FInterCert],'2001:db8:0::1');
  Verify([lLeaf,FInterCert],'[2001:db8::1]');
  ExpectReject([lLeaf,FInterCert],TLSAlertBadCertificate,'Other IPv4 address','192.0.2.2');
  ExpectReject([LeafCert(['192.0.2.1.nip.example','192.0.2.1x'],[]),FInterCert],TLSAlertBadCertificate,
    'IP address against DNS names','192.0.2.1');
end;


procedure TTestTLSX509Verify.TestCommonNameFallback;

var
  lLeaf: TBytes;

begin
  lLeaf:=MakeCert(FLeaf,FInter,[]);
  ExpectReject([lLeaf,FInterCert],TLSAlertBadCertificate,'Common name without AllowCommonName');
  FVerifier.AllowCommonName:=True;
  Verify([lLeaf,FInterCert]);
  ExpectReject([LeafCert(['other.example.com'],[]),FInterCert],TLSAlertBadCertificate,
    'Common name ignored with subjectAltName DNS names');
end;


procedure TTestTLSX509Verify.TestHostNameMismatch;

var
  lAlert: Integer;
  lError: String;

begin
  lAlert:=-1;
  lError:='';
  try
    Verify([FLeafCert,FInterCert],'other.example');
  except
    on E: ETLSError do
      begin
      lAlert:=E.Alert;
      lError:=E.Message;
      end;
  end;
  AssertEquals('Alert','bad_certificate',TLSAlertName(lAlert));
  AssertTrue('Message names the host ('+lError+')',Pos('other.example',lError)>0);
end;


procedure TTestTLSX509Verify.TestNameConstraintsDNS;

var
  lInter: TBytes;

begin
  lInter:=MakeCert(FInter,FRoot,[ExtCA,ExtNameConstraints(['example.com'],['secret.example.com'])]);
  Verify([FLeafCert,lInter]);
  ExpectReject([LeafCert(['www.example.org'],[]),lInter],TLSAlertBadCertificate,'Name outside permitted subtree',
    'www.example.org');
  ExpectReject([LeafCert(['www.example.com','host.secret.example.com'],[]),lInter],TLSAlertBadCertificate,
    'Name in excluded subtree');
  ExpectReject([LeafCert(['*.example.com'],[]),lInter],TLSAlertBadCertificate,
    'Wildcard covering an excluded name','www.example.com');
  ExpectReject([LeafCert(['www.badexample.com'],[]),lInter],TLSAlertBadCertificate,
    'Permitted subtree is matched on labels','www.badexample.com');
  lInter:=MakeCert(FInter,FRoot,[ExtCA,ExtNameConstraints(['.example.com'],[])]);
  Verify([LeafCert(['www.example.com'],[]),lInter]);
  ExpectReject([FLeafCert,lInter],TLSAlertBadCertificate,'Subdomain subtree excludes the domain itself');
  FVerifier.TrustStore.Clear;
  FVerifier.TrustStore.AddCertificate(MakeCert(FRoot,FRoot,[ExtCA,ExtNameConstraints(['example.net'],[])]));
  ExpectReject([FLeafCert,FInterCert],TLSAlertBadCertificate,'Name constraints of the trust anchor');
end;


procedure TTestTLSX509Verify.TestNameConstraintsIP;

var
  lInter: TBytes;

begin
  lInter:=MakeCert(FInter,FRoot,[ExtCA,ExtNameConstraints(['192.0.2.0/255.255.255.0'],[])]);
  Verify([LeafCert(['192.0.2.10'],[]),lInter],'192.0.2.10');
  ExpectReject([LeafCert(['198.51.100.1'],[]),lInter],TLSAlertBadCertificate,'Address outside permitted range',
    '198.51.100.1');
  ExpectReject([LeafCert(['2001:db8::1'],[]),lInter],TLSAlertBadCertificate,'IPv6 address with IPv4 ranges only',
    '2001:db8::1');
  lInter:=MakeCert(FInter,FRoot,[ExtCA,ExtNameConstraints([],['192.0.2.0/255.255.255.128'])]);
  ExpectReject([LeafCert(['192.0.2.10'],[]),lInter],TLSAlertBadCertificate,'Address in excluded range',
    '192.0.2.10');
  Verify([LeafCert(['192.0.2.200'],[]),lInter],'192.0.2.200');
end;


procedure TTestTLSX509Verify.TestRSAPKCS1SelfSigned;

var
  lCert: TBytes;
  lParsed: TTLSCertificate;

begin
  lCert:=PemCert(RSACert);
  lParsed:=TTLSCertificate.Create(lCert);
  try
    AssertEquals('Version 3',3,lParsed.Version);
    AssertTrue('sha256WithRSAEncryption self-signature',lParsed.CheckSignature(lParsed));
  finally
    lParsed.Free;
  end;
  FVerifier.TrustStore.AddCertificate(lCert);
  FVerifier.AllowCommonName:=True;
  FVerifier.VerificationTime:=EncodeDate(2027,1,1);
  Verify([lCert],'rsa.example');
  FVerifier.MinRSABits:=4096;
  ExpectReject([lCert],TLSAlertInsufficientSecurity,'RSA key below MinRSABits','rsa.example');
end;


procedure TTestTLSX509Verify.TestRSAPSSChain;

var
  lRoot, lLeaf: TBytes;
  lCert: TTLSCertificate;

begin
  lRoot:=PemCert(PSSRootCert);
  lLeaf:=PemCert(PSSLeafCert);
  lCert:=TTLSCertificate.Create(lLeaf);
  try
    FVerifier.VerificationTime:=lCert.NotBefore+1;
  finally
    lCert.Free;
  end;
  ExpectReject([lLeaf],TLSAlertUnknownCA,'PSS root not trusted','pss.example');
  FVerifier.TrustStore.AddCertificate(lRoot);
  Verify([lLeaf],'pss.example');
  lLeaf[Length(lLeaf)-5]:=lLeaf[Length(lLeaf)-5] xor $10;
  ExpectReject([lLeaf],TLSAlertUnknownCA,'Tampered PSS signature','pss.example');
end;


procedure TTestTLSX509Verify.TestTrustStore;

var
  lStore: TTLSTrustStore;
  lBundle: AnsiString;

begin
  lStore:=TTLSTrustStore.Create;
  try
    lBundle:=PSSRootCert+#10+RSACert+#10'-----BEGIN CERTIFICATE-----'#10'MAA='#10'-----END CERTIFICATE-----'#10;
    AssertEquals('Valid certificates of the bundle',2,lStore.AddCertificates(TextBytes(lBundle)));
    AssertEquals('Count',2,lStore.Count);
    AssertTrue('Contains the RSA certificate',lStore.Contains(PemCert(RSACert)));
    AssertFalse('Does not contain the test root',lStore.Contains(FRootCert));
    AssertEquals('DER certificates',2,lStore.AddCertificates(Concat(FRootCert,FInterCert)));
    AssertEquals('Count after DER',4,lStore.Count);
    lStore.AddCertificate(FRootCert);
    AssertEquals('Duplicates are not added',4,lStore.Count);
    AssertEquals('First certificate','PSS Root',lStore[0].DisplayName);
    lStore.Clear;
    AssertEquals('Cleared',0,lStore.Count);
    FVerifier.TrustStore:=lStore;
    ExpectReject([FLeafCert,FInterCert],TLSAlertUnknownCA,'Assigned empty store');
    lStore.AddCertificate(FRootCert);
    Verify([FLeafCert,FInterCert]);
    FVerifier.TrustStore:=nil;
    ExpectReject([FLeafCert,FInterCert],TLSAlertUnknownCA,'No store');
  finally
    lStore.Free;
  end;
end;


procedure TTestTLSX509Verify.TestTrustStoreDirectory;

const
  Files: array[0..4] of String = ('root.pem','inter.der','bundle.crt','junk.txt','empty');

var
  lStore: TTLSTrustStore;
  lDir, lName: String;

begin
  lDir:=IncludeTrailingPathDelimiter(GetTempDir(False))+'tlsstore'+IntToStr(GetProcessID)+PathDelim;
  AssertTrue('Create the directory',ForceDirectories(lDir+'sub'));
  lStore:=TTLSTrustStore.Create;
  try
    WriteBytesFile(lDir+'root.pem',TextBytes(PSSRootCert));
    WriteBytesFile(lDir+'inter.der',FInterCert);
    WriteBytesFile(lDir+'bundle.crt',TextBytes(PSSRootCert+#10+RSACert));
    WriteBytesFile(lDir+'junk.txt',TextBytes('not a certificate'));
    WriteBytesFile(lDir+'empty',nil);
    WriteBytesFile(lDir+'sub'+PathDelim+'root.der',FRootCert);
    AssertEquals('Certificates added from the directory',3,lStore.AddCertificatesFromDirectory(lDir));
    AssertTrue('Contains the DER intermediate',lStore.Contains(FInterCert));
    AssertTrue('Contains the RSA certificate of the bundle',lStore.Contains(PemCert(RSACert)));
    AssertFalse('Subdirectory is skipped',lStore.Contains(FRootCert));
    AssertEquals('Nothing new on a second load',0,lStore.AddCertificatesFromDirectory(lDir));
    AssertEquals('Missing directory',0,lStore.AddCertificatesFromDirectory(lDir+'missing'));
    FVerifier.TrustStore:=lStore;
    Verify([FLeafCert]);
  finally
    FVerifier.TrustStore:=nil;
    lStore.Free;
    for lName in Files do
      DeleteFile(lDir+lName);
    DeleteFile(lDir+'sub'+PathDelim+'root.der');
    RemoveDir(lDir+'sub');
    RemoveDir(lDir);
  end;
end;


procedure TTestTLSX509Verify.TestSystemTrustStore;

var
  lStore, lBundle: TTLSTrustStore;

begin
  lStore:=TLSSystemTrustStore;
  AssertSame('Shared store',lStore,TLSSystemTrustStore);
  if lStore.Count=0 then
    Ignore('No system trust store');
  if (GetEnvironmentVariable('SSL_CERT_FILE')='') and (GetEnvironmentVariable('SSL_CERT_DIR')='')
    and FileExists('/etc/ssl/certs/ca-certificates.crt') then
    begin
    lBundle:=TTLSTrustStore.Create;
    try
      lBundle.AddCertificatesFromFile('/etc/ssl/certs/ca-certificates.crt');
      AssertEquals('System store is the first bundle file',lBundle.Count,lStore.Count);
    finally
      lBundle.Free;
    end;
    end;
end;


procedure TTestTLSX509Verify.TestClientHandshake;

var
  lCredentials: TTLSKeyCredentials;
  lServerConfig: TTLSServerConfig;
  lClientConfig: TTLSClientConfig;
  lServer: TTLSServerConnection;
  lClient: TTLSClientConnection;
  lToServer, lToClient: TBytes;

begin
  lCredentials:=TTLSKeyCredentials.Create;
  lServerConfig:=TTLSServerConfig.Create;
  lClientConfig:=TTLSClientConfig.Create;
  lServer:=nil;
  lClient:=nil;
  try
    lCredentials.LoadCertificates(Concat(FLeafCert,FInterCert));
    lCredentials.LoadPrivateKey(FLeaf.PrivateKeyPKCS8);
    lCredentials.Validate;
    lServerConfig.Credentials:=lCredentials;
    lClientConfig.Verifier:=FVerifier;
    lServer:=TTLSServerConnection.Create(lServerConfig);
    lClient:=TTLSClientConnection.Create(lClientConfig,'www.example.com');
    lClient.Start;
    repeat
      lToServer:=lClient.TakeOutput;
      if Length(lToServer)>0 then
        lServer.Feed(lToServer);
      lToClient:=lServer.TakeOutput;
      if Length(lToClient)>0 then
        lClient.Feed(lToClient);
    until (Length(lToServer)=0) and (Length(lToClient)=0);
    AssertEquals('Client error','',lClient.ErrorMessage);
    AssertTrue('Client connected',lClient.State=tcsConnected);
    AssertTrue('Server connected',lServer.State=tcsConnected);
  finally
    lClient.Free;
    lServer.Free;
    lClientConfig.Free;
    lServerConfig.Free;
    lCredentials.Free;
  end;
end;


procedure TTestTLSX509Verify.TestClientHandshakeWrongHost;

var
  lCredentials: TTLSKeyCredentials;
  lServerConfig: TTLSServerConfig;
  lClientConfig: TTLSClientConfig;
  lServer: TTLSServerConnection;
  lClient: TTLSClientConnection;
  lToServer, lToClient: TBytes;

begin
  lCredentials:=TTLSKeyCredentials.Create;
  lServerConfig:=TTLSServerConfig.Create;
  lClientConfig:=TTLSClientConfig.Create;
  lServer:=nil;
  lClient:=nil;
  try
    lCredentials.LoadCertificates(Concat(FLeafCert,FInterCert));
    lCredentials.LoadPrivateKey(FLeaf.PrivateKeyPKCS8);
    lServerConfig.Credentials:=lCredentials;
    lClientConfig.Verifier:=FVerifier;
    lServer:=TTLSServerConnection.Create(lServerConfig);
    lClient:=TTLSClientConnection.Create(lClientConfig,'mail.example.com');
    lClient.Start;
    repeat
      lToServer:=lClient.TakeOutput;
      if Length(lToServer)>0 then
        lServer.Feed(lToServer);
      lToClient:=lServer.TakeOutput;
      if Length(lToClient)>0 then
        lClient.Feed(lToClient);
    until (Length(lToServer)=0) and (Length(lToClient)=0);
    AssertTrue('Client failed',lClient.State=tcsFailed);
    AssertEquals('Alert sent','bad_certificate',TLSAlertName(lClient.AlertSent));
    AssertEquals('Server received the alert','bad_certificate',TLSAlertName(lServer.PeerAlert));
  finally
    lClient.Free;
    lServer.Free;
    lClientConfig.Free;
    lServerConfig.Free;
    lCredentials.Free;
  end;
end;


initialization
  RegisterTest(TTestTLSX509Verify);
end.
