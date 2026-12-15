{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    X.509 certificate parsing, certification path validation (RFC 5280) and host name matching (RFC 6125).

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.X509Verify;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpTls.Consts, FpTls.Types, FpTls.Der, FpTls.Signatures, FpTls.Client;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, FpTls.Consts, FpTls.Types, FpTls.Der, FpTls.Signatures, FpTls.Client;
{$ENDIF FPC_DOTTEDUNITS}

const
  OIDSubjectKeyIdentifier = '2.5.29.14';
  OIDAuthorityKeyIdentifier = '2.5.29.35';
  OIDNameConstraints = '2.5.29.30';
  OIDCertificatePolicies = '2.5.29.32';
  OIDPolicyMappings = '2.5.29.33';
  OIDPolicyConstraints = '2.5.29.36';
  OIDInhibitAnyPolicy = '2.5.29.54';
  OIDAnyExtendedKeyUsage = '2.5.29.37.0';
  OIDClientAuth = '1.3.6.1.5.5.7.3.2';
  OIDSha256WithRSA = '1.2.840.113549.1.1.11';
  OIDSha384WithRSA = '1.2.840.113549.1.1.12';
  OIDSha512WithRSA = '1.2.840.113549.1.1.13';
  OIDRSASSAPSS = '1.2.840.113549.1.1.10';
  OIDMGF1 = '1.2.840.113549.1.1.8';
  OIDECDSAWithSHA384 = '1.2.840.10045.4.3.3';
  OIDECDSAWithSHA512 = '1.2.840.10045.4.3.4';
  OIDSHA256 = '2.16.840.1.101.3.4.2.1';
  OIDSHA384 = '2.16.840.1.101.3.4.2.2';
  OIDSHA512 = '2.16.840.1.101.3.4.2.3';

type
  // Bits of the keyUsage extension (RFC 5280 section 4.2.1.3).
  TTLSKeyUsage = (tkuDigitalSignature, tkuNonRepudiation, tkuKeyEncipherment, tkuDataEncipherment, tkuKeyAgreement,
    tkuKeyCertSign, tkuCRLSign, tkuEncipherOnly, tkuDecipherOnly);
  TTLSKeyUsages = set of TTLSKeyUsage;

  TTLSByteArrays = array of TBytes;

  // dNSName and iPAddress subtrees of a nameConstraints extension.
  TTLSNameSubtrees = record
    // DNS name subtrees, lowercase.
    DNSNames: TStringArray;
    // IP address subtrees: address followed by mask, 8 or 32 bytes.
    IPRanges: TTLSByteArrays;
  end;

  // Parsed DER X.509 certificate.
  TTLSCertificate = class
  private
    FData: TBytes;
    FTBS: TBytes;
    FSignatureAlgorithm: TBytes;
    FSignature: TBytes;
    FVersion: Integer;
    FSerialNumber: TBytes;
    FIssuer: TBytes;
    FSubject: TBytes;
    FNotBefore: TDateTime;
    FNotAfter: TDateTime;
    FPublicKeyInfo: TBytes;
    FPublicKey: TTLSPublicKey;
    FCommonNames: TStringArray;
    FHasBasicConstraints: Boolean;
    FIsCA: Boolean;
    FPathLength: Integer;
    FHasKeyUsage: Boolean;
    FKeyUsage: TTLSKeyUsages;
    FHasExtKeyUsage: Boolean;
    FExtKeyUsage: TStringArray;
    FHasSubjectAltName: Boolean;
    FDNSNames: TStringArray;
    FIPAddresses: TTLSByteArrays;
    FSubjectKeyId: TBytes;
    FAuthorityKeyId: TBytes;
    FHasNameConstraints: Boolean;
    FPermitted: TTLSNameSubtrees;
    FExcluded: TTLSNameSubtrees;
    FUnknownCriticalExtension: String;
    procedure Parse;
    procedure ParseTBS;
    procedure ParseSubjectNames;
    procedure ParseExtensions(var aReader: TDerReader);
    procedure ParseExtension(const aOID: String; aCritical: Boolean; const aValue: TBytes);
    function DNSNamePermitted(const aName: String): Boolean;
    function IPAddressPermitted(const aAddress: TBytes): Boolean;
  public
    // Parse the DER certificate aData; ETLSError with bad_certificate when it is malformed.
    constructor Create(const aData: TBytes);
    // True when the subject and issuer names are equal.
    function IsSelfIssued: Boolean;
    // True when aCert names this certificate as issuer: equal names and, when both are present, key identifiers.
    function CanIssue(aCert: TTLSCertificate): Boolean;
    // True when the signature is valid for the key of aIssuer with a supported signature algorithm.
    function CheckSignature(aIssuer: TTLSCertificate): Boolean;
    // True when aTime (UTC) lies in the validity period.
    function ValidAt(aTime: TDateTime): Boolean;
    // True when extKeyUsage is absent or contains serverAuth or anyExtendedKeyUsage.
    function AllowsServerAuth: Boolean;
    // True when the host name or IP address aHost matches a subjectAltName entry. With aAllowCommonName, a
    // certificate without DNS and IP entries is matched on its subject common name.
    function MatchesHostName(const aHost: String; aAllowCommonName: Boolean): Boolean;
    // True when the DNS and IP names of aCert satisfy the name constraints; aUseCommonName adds the common names
    // of a certificate without subjectAltName DNS and IP entries.
    function PermitsNames(aCert: TTLSCertificate; aUseCommonName: Boolean): Boolean;
    // First common name, or the serial number in hexadecimal.
    function DisplayName: String;
    // Complete DER encoding.
    property Data: TBytes read FData;
    // DER encoding of the TBSCertificate.
    property TBSCertificate: TBytes read FTBS;
    // DER AlgorithmIdentifier of the signature.
    property SignatureAlgorithm: TBytes read FSignatureAlgorithm;
    // Signature value.
    property Signature: TBytes read FSignature;
    // Certificate version: 1, 2 or 3.
    property Version: Integer read FVersion;
    // Serial number contents.
    property SerialNumber: TBytes read FSerialNumber;
    // DER encoding of the issuer name.
    property Issuer: TBytes read FIssuer;
    // DER encoding of the subject name.
    property Subject: TBytes read FSubject;
    // Start of the validity period, UTC.
    property NotBefore: TDateTime read FNotBefore;
    // End of the validity period, UTC.
    property NotAfter: TDateTime read FNotAfter;
    // DER SubjectPublicKeyInfo.
    property PublicKeyInfo: TBytes read FPublicKeyInfo;
    // Subject public key; KeyType is tpkNone for an unsupported algorithm.
    property PublicKey: TTLSPublicKey read FPublicKey;
    // Common name attributes of the subject.
    property CommonNames: TStringArray read FCommonNames;
    // True when the basicConstraints extension is present.
    property HasBasicConstraints: Boolean read FHasBasicConstraints;
    // True when basicConstraints marks the certificate as a CA.
    property IsCA: Boolean read FIsCA;
    // pathLenConstraint of basicConstraints; -1 when absent.
    property PathLength: Integer read FPathLength;
    // True when the keyUsage extension is present.
    property HasKeyUsage: Boolean read FHasKeyUsage;
    // Bits of the keyUsage extension.
    property KeyUsage: TTLSKeyUsages read FKeyUsage;
    // True when the extKeyUsage extension is present.
    property HasExtKeyUsage: Boolean read FHasExtKeyUsage;
    // Purposes of the extKeyUsage extension, as dotted object identifiers.
    property ExtKeyUsage: TStringArray read FExtKeyUsage;
    // True when the subjectAltName extension is present.
    property HasSubjectAltName: Boolean read FHasSubjectAltName;
    // dNSName entries of subjectAltName, lowercase, without a final dot.
    property DNSNames: TStringArray read FDNSNames;
    // iPAddress entries of subjectAltName: 4 or 16 bytes.
    property IPAddresses: TTLSByteArrays read FIPAddresses;
    // subjectKeyIdentifier; empty when absent.
    property SubjectKeyId: TBytes read FSubjectKeyId;
    // keyIdentifier of authorityKeyIdentifier; empty when absent.
    property AuthorityKeyId: TBytes read FAuthorityKeyId;
    // True when the nameConstraints extension is present.
    property HasNameConstraints: Boolean read FHasNameConstraints;
    // Permitted subtrees of nameConstraints.
    property PermittedSubtrees: TTLSNameSubtrees read FPermitted;
    // Excluded subtrees of nameConstraints.
    property ExcludedSubtrees: TTLSNameSubtrees read FExcluded;
    // Object identifier of the first critical extension that is not processed; empty when there is none.
    property UnknownCriticalExtension: String read FUnknownCriticalExtension;
  end;

  // Trusted certificates: the trust anchors of path validation.
  TTLSTrustStore = class
  private
    FCertificates: array of TTLSCertificate;
    function GetCount: Integer;
    function GetCertificate(aIndex: Integer): TTLSCertificate;
    function AddIfValid(const aData: TBytes): Boolean;
    procedure AddFileIfValid(const aFileName: String);
  public
    destructor Destroy; override;
    // Remove all certificates.
    procedure Clear;
    // Add the DER certificate aData unless it is present; ETLSError when it is malformed.
    procedure AddCertificate(const aData: TBytes);
    // Add the certificates in aData: PEM CERTIFICATE blocks or concatenated DER certificates. Malformed
    // certificates of PEM data are skipped. Returns the number of certificates read.
    function AddCertificates(const aData: TBytes): Integer;
    // Add the certificates of the PEM or DER file aFileName. Returns the number of certificates read.
    function AddCertificatesFromFile(const aFileName: String): Integer;
    // Add the certificates of the PEM or DER files in aDirectory; subdirectories, unreadable files and malformed
    // certificates are skipped. Returns the number of certificates added.
    function AddCertificatesFromDirectory(const aDirectory: String): Integer;
    // Add the trusted root certificates of the operating system. SSL_CERT_FILE and SSL_CERT_DIR (a list of
    // directories), when set, replace the platform defaults:
    //   Windows: the ROOT system store;
    //   macOS: the system anchors of the keychain, else /etc/ssl/cert.pem;
    //   other platforms: the first bundle file of a list of known locations, else a known directory.
    // Returns the number of certificates added; 0 when none are found.
    function AddSystemCertificates: Integer;
    // True when a certificate with the DER encoding aData is present.
    function Contains(const aData: TBytes): Boolean;
    // Number of certificates.
    property Count: Integer read GetCount;
    // Certificates in the order of adding.
    property Certificates[aIndex: Integer]: TTLSCertificate read GetCertificate; default;
  end;

  // Certificate verifier with path validation against a trust store and host name matching.
  // Name constraints are applied to dNSName and iPAddress names. Revocation is not checked.
  TTLSX509Verifier = class(TTLSCertificateVerifier)
  private
    FTrustStore: TTLSTrustStore;
    FOwnsTrustStore: Boolean;
    FCheckHostName: Boolean;
    FAllowCommonName: Boolean;
    FVerificationTime: TDateTime;
    FMaxIntermediates: Integer;
    FMinRSABits: Integer;
    procedure SetTrustStore(aValue: TTLSTrustStore);
  public
    // Verifier with an empty trust store of its own.
    constructor Create;
    destructor Destroy; override;
    // Check aChain for aHostName: build a path from the server certificate through the other certificates of
    // aChain to a certificate of TrustStore and validate it. Raises ETLSError with the alert to send.
    procedure VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String); override;
    // Trust anchors; nil for none. Assigning a store releases an owned store; the assigned store is not owned.
    property TrustStore: TTLSTrustStore read FTrustStore write SetTrustStore;
    // Match the server certificate against the host name; True by default.
    property CheckHostName: Boolean read FCheckHostName write FCheckHostName;
    // Match the subject common name of a certificate without subjectAltName names; False by default.
    property AllowCommonName: Boolean read FAllowCommonName write FAllowCommonName;
    // Time (UTC) of the validity check; 0, the default, is the current time.
    property VerificationTime: TDateTime read FVerificationTime write FVerificationTime;
    // Largest number of intermediate certificates in a path; 8 by default.
    property MaxIntermediates: Integer read FMaxIntermediates write FMaxIntermediates;
    // Smallest accepted RSA key in a path in bits; 2048 by default.
    property MinRSABits: Integer read FMinRSABits write FMinRSABits;
  end;

// Hash and padding of the DER AlgorithmIdentifier aAlgorithm of a certificate signature: sha256/384/512 with RSA,
// RSASSA-PSS with SHA-2, MGF1 with the same hash and a salt of the hash length, ECDSA with SHA-2.
// False for any other algorithm.
function TLSCertificateSignatureAlgorithm(const aAlgorithm: TBytes; out aHash: TTLSSignatureHash;
  out aPadding: TTLSSignaturePadding): Boolean;
// True when the lowercase host name aHost matches the subjectAltName DNS name aPattern, which may have a
// wildcard as complete left-most label.
function TLSMatchDNSName(const aPattern, aHost: String): Boolean;
// Shared trust store with the certificates of AddSystemCertificates, loaded on first use and safe to use from
// several threads; it is freed when the program ends and is not to be changed or freed by the caller.
function TLSSystemTrustStore: TTLSTrustStore;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Hash.Pem;
{$ELSE FPC_DOTTEDUNITS}
uses
  fppem;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrMalformed = 'Malformed certificate: %s';
  SErrTime = 'invalid time';
  SErrVersion = 'unsupported version %d';
  SErrAlgorithmMismatch = 'signature algorithm differs from the TBSCertificate';
  SErrUnusedBits = 'bit string with unused bits';
  SErrDuplicateExtension = 'duplicate extension %s';
  SErrExtensionsVersion = 'extensions in a version %d certificate';
  SErrEmptyAltName = 'empty subjectAltName';
  SErrDNSName = 'invalid dNSName';
  SErrIPAddress = 'iPAddress of %d bytes';
  SErrNoHostName = 'No host name to verify the certificate against';
  SErrHostName = 'Certificate of %s does not match host %s';
  SErrUnknownCA = 'No trusted certification path for %s';
  SErrValidity = 'Certificate of %s is not valid at the current time';
  SErrCriticalExtension = 'Certificate of %s has the unsupported critical extension %s';
  SErrRSAKeySize = 'Certificate of %s has an RSA key of %d bits, %d required';
  SErrLeafKeyUsage = 'Certificate of %s does not allow digital signatures';
  SErrServerAuth = 'Certificate of %s does not allow server authentication';
  SErrNotCA = 'Certificate of %s is not a CA certificate';
  SErrCertSign = 'Certificate of %s does not allow certificate signing';
  SErrPathLength = 'Path length constraint of %s exceeded';
  SErrNameConstraints = 'Names of %s violate the name constraints of %s';

{$IF DEFINED(MSWINDOWS) AND NOT DEFINED(WINCE)}
{$DEFINE TLS_WINDOWS_STORE}
{$ELSEIF DEFINED(DARWIN) AND NOT DEFINED(IPHONE) AND NOT DEFINED(IOS)}
{$DEFINE TLS_KEYCHAIN_STORE}
{$ENDIF}

{$IFNDEF TLS_WINDOWS_STORE}
const
  SystemCertificateFiles: array[0..11] of String = (
    '/etc/ssl/certs/ca-certificates.crt',
    '/etc/pki/tls/certs/ca-bundle.crt',
    '/etc/ssl/ca-bundle.pem',
    '/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem',
    '/etc/pki/tls/cacert.pem',
    '/etc/ssl/cert.pem',
    '/usr/local/etc/ssl/cert.pem',
    '/usr/local/share/certs/ca-root-nss.crt',
    '/etc/openssl/certs/ca-certificates.crt',
    '/etc/certs/ca-certificates.crt',
    '/var/ssl/certs/ca-bundle.crt',
    '/boot/system/data/ssl/CARootCertificates.pem');
  SystemCertificateDirectories: array[0..4] of String = (
    '/etc/ssl/certs',
    '/etc/pki/tls/certs',
    '/etc/openssl/certs',
    '/apex/com.android.conscrypt/cacerts',
    '/system/etc/security/cacerts');
{$ENDIF}

{$IFDEF TLS_WINDOWS_STORE}
type
  // CERT_CONTEXT of crypt32.
  PCertContext = ^TCertContext;
  TCertContext = record
    dwCertEncodingType: DWord;
    pbCertEncoded: PByte;
    cbCertEncoded: DWord;
    pCertInfo: Pointer;
    hCertStore: Pointer;
  end;

function CertOpenSystemStoreW(hProv: PtrUInt; szSubsystemProtocol: PWideChar): Pointer; stdcall;
  external 'crypt32.dll';
function CertEnumCertificatesInStore(hCertStore: Pointer; pPrevCertContext: PCertContext): PCertContext; stdcall;
  external 'crypt32.dll';
function CertCloseStore(hCertStore: Pointer; dwFlags: DWord): LongBool; stdcall; external 'crypt32.dll';
{$ENDIF}

{$IFDEF TLS_KEYCHAIN_STORE}
{$linkframework CoreFoundation}
{$linkframework Security}

function SecTrustCopyAnchorCertificates(out aAnchors: Pointer): Int32; cdecl; external;
function SecCertificateCopyData(aCertificate: Pointer): Pointer; cdecl; external;
function CFArrayGetCount(aArray: Pointer): PtrInt; cdecl; external;
function CFArrayGetValueAtIndex(aArray: Pointer; aIndex: PtrInt): Pointer; cdecl; external;
function CFDataGetLength(aData: Pointer): PtrInt; cdecl; external;
function CFDataGetBytePtr(aData: Pointer): PByte; cdecl; external;
procedure CFRelease(aObject: Pointer); cdecl; external;
{$ENDIF}

var
  SystemStore: TTLSTrustStore;
  SystemStoreLock: TRTLCriticalSection;


// Raise EDerError with message aMsg.
procedure Malformed(const aMsg: String);

begin
  raise EDerError.Create(aMsg);
end;


// aBytes as a single-byte string.
function BytesToText(const aBytes: TBytes): AnsiString;

begin
  SetString(Result,PAnsiChar(PByte(aBytes)),Length(aBytes));
end;


// Append aValue to aList.
procedure AddString(var aList: TStringArray; const aValue: String);

var
  lCount: Integer;

begin
  lCount:=Length(aList);
  SetLength(aList,lCount+1);
  aList[lCount]:=aValue;
end;


// Append aValue to aList.
procedure AddBytes(var aList: TTLSByteArrays; const aValue: TBytes);

var
  lCount: Integer;

begin
  lCount:=Length(aList);
  SetLength(aList,lCount+1);
  aList[lCount]:=aValue;
end;


// UTCTime or GeneralizedTime element of aReader as a UTC time.
function ReadTime(var aReader: TDerReader): TDateTime;

var
  lTag: Byte;
  lText: AnsiString;
  lPos, lYear, lMonth, lDay, lHour, lMinute, lSecond: Integer;
  lDate, lTime: TDateTime;

  function Digits(aCount: Integer): Integer;

  var
    J: Integer;

  begin
    Result:=0;
    for J:=1 to aCount do
      begin
      if not (lText[lPos] in ['0'..'9']) then
        Malformed(SErrTime);
      Result:=Result*10+Ord(lText[lPos])-Ord('0');
      Inc(lPos);
      end;
  end;

begin
  lText:=BytesToText(aReader.Next(lTag).Bytes);
  lPos:=1;
  case lTag of
    DerUTCTime:
      begin
      if Length(lText)<>13 then
        Malformed(SErrTime);
      lYear:=Digits(2);
      if lYear<50 then
        Inc(lYear,2000)
      else
        Inc(lYear,1900);
      end;
    DerGeneralizedTime:
      begin
      if Length(lText)<>15 then
        Malformed(SErrTime);
      lYear:=Digits(4);
      end;
  else
    Malformed(SErrTime);
    lYear:=0;
  end;
  lMonth:=Digits(2);
  lDay:=Digits(2);
  lHour:=Digits(2);
  lMinute:=Digits(2);
  lSecond:=Digits(2);
  if (lText[lPos]<>'Z') or not TryEncodeDate(lYear,lMonth,lDay,lDate)
    or not TryEncodeTime(lHour,lMinute,lSecond,0,lTime) then
    Malformed(SErrTime);
  Result:=lDate+lTime;
end;


// Hash of the AlgorithmIdentifier contents aAlgorithm: a SHA-2 OID with absent or NULL parameters.
function ReadHashAlgorithm(var aAlgorithm: TDerReader; out aHash: TTLSSignatureHash): Boolean;

var
  lOID: String;

begin
  lOID:=aAlgorithm.ReadOID;
  Result:=True;
  if lOID=OIDSHA256 then
    aHash:=tshSHA256
  else if lOID=OIDSHA384 then
    aHash:=tshSHA384
  else if lOID=OIDSHA512 then
    aHash:=tshSHA512
  else
    begin
    aHash:=tshSHA256;
    Exit(False);
    end;
  if not aAlgorithm.AtEnd then
    aAlgorithm.Expect(DerNull);
  aAlgorithm.ExpectEnd;
end;


// Hash of the RSASSA-PSS-params contents aParams; False unless MGF1 uses the same hash and the salt has its length.
function ReadPSSParameters(var aParams: TDerReader; out aHash: TTLSSignatureHash): Boolean;

const
  HashLengths: array[TTLSSignatureHash] of Integer = (32, 48, 64);

var
  lField, lAlgorithm, lInner: TDerReader;
  lMaskHash: TTLSSignatureHash;

begin
  aHash:=tshSHA256;
  Result:=False;
  if not aParams.Optional(DerContext,lField) then
    Exit;
  lAlgorithm:=lField.Expect(DerSequence);
  lField.ExpectEnd;
  if not ReadHashAlgorithm(lAlgorithm,aHash) then
    Exit;
  if not aParams.Optional(DerContext+1,lField) then
    Exit;
  lAlgorithm:=lField.Expect(DerSequence);
  lField.ExpectEnd;
  if lAlgorithm.ReadOID<>OIDMGF1 then
    Exit;
  lInner:=lAlgorithm.Expect(DerSequence);
  lAlgorithm.ExpectEnd;
  if not ReadHashAlgorithm(lInner,lMaskHash) or (lMaskHash<>aHash) then
    Exit;
  if not aParams.Optional(DerContext+2,lField) then
    Exit;
  if lField.ReadSmallInt<>HashLengths[aHash] then
    Exit;
  lField.ExpectEnd;
  if aParams.Optional(DerContext+3,lField) then
    begin
    if lField.ReadSmallInt<>1 then
      Exit;
    lField.ExpectEnd;
    end;
  aParams.ExpectEnd;
  Result:=True;
end;


function TLSCertificateSignatureAlgorithm(const aAlgorithm: TBytes; out aHash: TTLSSignatureHash;
  out aPadding: TTLSSignaturePadding): Boolean;

var
  R, lAlgorithm, lParams: TDerReader;
  lOID: String;

begin
  aHash:=tshSHA256;
  aPadding:=tspECDSA;
  Result:=False;
  try
    R.Init(aAlgorithm);
    lAlgorithm:=R.Expect(DerSequence);
    R.ExpectEnd;
    lOID:=lAlgorithm.ReadOID;
    if (lOID=OIDECDSAWithSHA256) or (lOID=OIDECDSAWithSHA384) or (lOID=OIDECDSAWithSHA512) then
      begin
      if lOID=OIDECDSAWithSHA384 then
        aHash:=tshSHA384
      else if lOID=OIDECDSAWithSHA512 then
        aHash:=tshSHA512;
      Result:=lAlgorithm.AtEnd;
      end
    else if (lOID=OIDSha256WithRSA) or (lOID=OIDSha384WithRSA) or (lOID=OIDSha512WithRSA) then
      begin
      aPadding:=tspPKCS1;
      if lOID=OIDSha384WithRSA then
        aHash:=tshSHA384
      else if lOID=OIDSha512WithRSA then
        aHash:=tshSHA512;
      if not lAlgorithm.AtEnd then
        lAlgorithm.Expect(DerNull);
      lAlgorithm.ExpectEnd;
      Result:=True;
      end
    else if lOID=OIDRSASSAPSS then
      begin
      aPadding:=tspPSS;
      lParams:=lAlgorithm.Expect(DerSequence);
      lAlgorithm.ExpectEnd;
      Result:=ReadPSSParameters(lParams,aHash);
      end;
  except
    on E: EDerError do
      Result:=False;
  end;
end;


function TLSMatchDNSName(const aPattern, aHost: String): Boolean;

var
  lRest: String;
  lDot: Integer;

begin
  if Pos('*',aPattern)=0 then
    Exit(aPattern=aHost);
  Result:=False;
  if Copy(aPattern,1,2)<>'*.' then
    Exit;
  lRest:=Copy(aPattern,3,MaxInt);
  if (Pos('*',lRest)>0) or (Pos('.',lRest)=0) then
    Exit;
  lDot:=Pos('.',aHost);
  Result:=(lDot>1) and (Copy(aHost,lDot+1,MaxInt)=lRest);
end;


// True when the DNS name aName lies in the dNSName subtree aBase.
function DNSInSubtree(const aName, aBase: String): Boolean;

var
  lSuffix: String;

begin
  if aBase='' then
    Exit(True);
  if aBase[1]='.' then
    lSuffix:=aBase
  else
    begin
    if aName=aBase then
      Exit(True);
    lSuffix:='.'+aBase;
    end;
  Result:=(Length(aName)>Length(lSuffix)) and (Copy(aName,Length(aName)-Length(lSuffix)+1,MaxInt)=lSuffix);
end;


// True when the IP address aAddress lies in aRange, an address followed by a mask of the same length.
function IPInRange(const aAddress, aRange: TBytes): Boolean;

var
  I, lCount: Integer;

begin
  lCount:=Length(aAddress);
  Result:=Length(aRange)=2*lCount;
  if Result then
    for I:=0 to lCount-1 do
      if (aAddress[I] and aRange[lCount+I])<>(aRange[I] and aRange[lCount+I]) then
        Exit(False);
end;


// Host name aHost in lowercase without a final dot or the brackets of an IPv6 literal.
function NormalizeHost(const aHost: String): String;

begin
  Result:=LowerCase(aHost);
  if (Result<>'') and (Result[Length(Result)]='.') then
    SetLength(Result,Length(Result)-1);
  if (Length(Result)>2) and (Result[1]='[') and (Result[Length(Result)]=']') then
    Result:=Copy(Result,2,Length(Result)-2);
end;


{ TTLSCertificate }

constructor TTLSCertificate.Create(const aData: TBytes);

begin
  FData:=aData;
  FPathLength:=-1;
  try
    Parse;
  except
    on E: EDerError do
      raise ETLSError.CreateAlertFmt(TLSAlertBadCertificate,SErrMalformed,[E.Message]);
  end;
end;


procedure TTLSCertificate.Parse;

var
  R, lCert, lTBS: TDerReader;
  lBits, lTBSAlgorithm: TBytes;
  lVersion: TDerReader;

begin
  R.Init(FData);
  lCert:=R.Expect(DerSequence);
  R.ExpectEnd;
  if lCert.PeekTag<>DerSequence then
    lCert.Expect(DerSequence);
  FTBS:=lCert.NextElement;
  if lCert.PeekTag<>DerSequence then
    lCert.Expect(DerSequence);
  FSignatureAlgorithm:=lCert.NextElement;
  lBits:=lCert.Expect(DerBitString).Bytes;
  lCert.ExpectEnd;
  if (Length(lBits)=0) or (lBits[0]<>0) then
    Malformed(SErrUnusedBits);
  FSignature:=Copy(lBits,1,Length(lBits)-1);
  R.Init(FTBS);
  lTBS:=R.Expect(DerSequence);
  FVersion:=1;
  if lTBS.Optional(DerContext,lVersion) then
    begin
    FVersion:=lVersion.ReadSmallInt+1;
    lVersion.ExpectEnd;
    end;
  if FVersion>3 then
    Malformed(Format(SErrVersion,[FVersion]));
  FSerialNumber:=lTBS.Expect(DerInteger).Bytes;
  if lTBS.PeekTag<>DerSequence then
    lTBS.Expect(DerSequence);
  lTBSAlgorithm:=lTBS.NextElement;
  if not TLSSameBytes(lTBSAlgorithm,FSignatureAlgorithm) then
    Malformed(SErrAlgorithmMismatch);
  ParseTBS;
end;


procedure TTLSCertificate.ParseTBS;

var
  R, lTBS, lValidity, lSkip: TDerReader;
  lTag: Byte;
  I: Integer;

begin
  R.Init(FTBS);
  lTBS:=R.Expect(DerSequence);
  lTBS.Optional(DerContext,lSkip);
  // serialNumber, signature
  for I:=1 to 2 do
    lTBS.Next(lTag);
  if lTBS.PeekTag<>DerSequence then
    lTBS.Expect(DerSequence);
  FIssuer:=lTBS.NextElement;
  lValidity:=lTBS.Expect(DerSequence);
  FNotBefore:=ReadTime(lValidity);
  FNotAfter:=ReadTime(lValidity);
  lValidity.ExpectEnd;
  if lTBS.PeekTag<>DerSequence then
    lTBS.Expect(DerSequence);
  FSubject:=lTBS.NextElement;
  if lTBS.PeekTag<>DerSequence then
    lTBS.Expect(DerSequence);
  FPublicKeyInfo:=lTBS.NextElement;
  FPublicKey.LoadSubjectPublicKeyInfo(FPublicKeyInfo);
  lTBS.Optional(DerContextPrimitive+1,lSkip);
  lTBS.Optional(DerContextPrimitive+2,lSkip);
  if not lTBS.AtEnd then
    begin
    if FVersion<>3 then
      Malformed(Format(SErrExtensionsVersion,[FVersion]));
    ParseExtensions(lTBS);
    end;
  lTBS.ExpectEnd;
  ParseSubjectNames;
end;


procedure TTLSCertificate.ParseSubjectNames;

var
  R, lName, lSet, lAttribute, lValue: TDerReader;
  lOID: String;
  lTag: Byte;

begin
  R.Init(FSubject);
  lName:=R.Expect(DerSequence);
  while not lName.AtEnd do
    begin
    lSet:=lName.Expect(DerSet);
    while not lSet.AtEnd do
      begin
      lAttribute:=lSet.Expect(DerSequence);
      lOID:=lAttribute.ReadOID;
      lValue:=lAttribute.Next(lTag);
      if (lOID=OIDCommonName) and (lTag in [DerUTF8String,DerPrintableString,DerIA5String,$14]) then
        AddString(FCommonNames,BytesToText(lValue.Bytes));
      end;
    end;
end;


procedure TTLSCertificate.ParseExtensions(var aReader: TDerReader);

var
  lWrapper, lList, lExtension: TDerReader;
  lSeen: TStringArray;
  lOID, lSeenOID: String;
  lCritical: Boolean;
  lFlag, lValue: TBytes;

begin
  lWrapper:=aReader.Expect(DerContext+3);
  lList:=lWrapper.Expect(DerSequence);
  lWrapper.ExpectEnd;
  lSeen:=nil;
  while not lList.AtEnd do
    begin
    lExtension:=lList.Expect(DerSequence);
    lOID:=lExtension.ReadOID;
    for lSeenOID in lSeen do
      if lSeenOID=lOID then
        Malformed(Format(SErrDuplicateExtension,[lOID]));
    AddString(lSeen,lOID);
    lCritical:=False;
    if lExtension.PeekTag=DerBoolean then
      begin
      lFlag:=lExtension.Expect(DerBoolean).Bytes;
      lCritical:=(Length(lFlag)=1) and (lFlag[0]<>0);
      end;
    lValue:=lExtension.Expect(DerOctetString).Bytes;
    lExtension.ExpectEnd;
    ParseExtension(lOID,lCritical,lValue);
    end;
end;


procedure TTLSCertificate.ParseExtension(const aOID: String; aCritical: Boolean; const aValue: TBytes);

var
  R, lSeq, lItem, lTrees: TDerReader;
  lTag: Byte;
  lBits, lAddress: TBytes;
  lName: String;
  I: Integer;
  lUsage: TTLSKeyUsage;

  procedure ReadSubtrees(var aTrees: TDerReader; var aOut: TTLSNameSubtrees);

  var
    lSubtree, lBase: TDerReader;
    lBaseTag: Byte;
    lRange: TBytes;

  begin
    while not aTrees.AtEnd do
      begin
      lSubtree:=aTrees.Expect(DerSequence);
      lBase:=lSubtree.Next(lBaseTag);
      case lBaseTag of
        DerContextPrimitive+2:
          AddString(aOut.DNSNames,LowerCase(BytesToText(lBase.Bytes)));
        DerContextPrimitive+7:
          begin
          lRange:=lBase.Bytes;
          if (Length(lRange)<>8) and (Length(lRange)<>32) then
            Malformed(Format(SErrIPAddress,[Length(lRange)]));
          AddBytes(aOut.IPRanges,lRange);
          end;
      end;
      end;
  end;

begin
  R.Init(aValue);
  if aOID=OIDBasicConstraints then
    begin
    FHasBasicConstraints:=True;
    lSeq:=R.Expect(DerSequence);
    if not lSeq.AtEnd and (lSeq.PeekTag=DerBoolean) then
      begin
      lBits:=lSeq.Expect(DerBoolean).Bytes;
      FIsCA:=(Length(lBits)=1) and (lBits[0]<>0);
      end;
    if not lSeq.AtEnd then
      FPathLength:=lSeq.ReadSmallInt;
    lSeq.ExpectEnd;
    end
  else if aOID=OIDKeyUsage then
    begin
    FHasKeyUsage:=True;
    lBits:=R.Expect(DerBitString).Bytes;
    if Length(lBits)=0 then
      Malformed(SErrUnusedBits);
    for lUsage:=Low(TTLSKeyUsage) to High(TTLSKeyUsage) do
      begin
      I:=Ord(lUsage);
      if (1+I div 8<Length(lBits)) and ((lBits[1+I div 8] shr (7-I mod 8)) and 1<>0) then
        Include(FKeyUsage,lUsage);
      end;
    end
  else if aOID=OIDExtKeyUsage then
    begin
    FHasExtKeyUsage:=True;
    lSeq:=R.Expect(DerSequence);
    while not lSeq.AtEnd do
      AddString(FExtKeyUsage,lSeq.ReadOID);
    end
  else if aOID=OIDSubjectAltName then
    begin
    FHasSubjectAltName:=True;
    lSeq:=R.Expect(DerSequence);
    if lSeq.AtEnd then
      Malformed(SErrEmptyAltName);
    while not lSeq.AtEnd do
      begin
      lItem:=lSeq.Next(lTag);
      case lTag of
        DerContextPrimitive+2:
          begin
          lName:=BytesToText(lItem.Bytes);
          for I:=1 to Length(lName) do
            if not (lName[I] in [#33..#126]) then
              Malformed(SErrDNSName);
          lName:=LowerCase(lName);
          if (lName<>'') and (lName[Length(lName)]='.') then
            SetLength(lName,Length(lName)-1);
          AddString(FDNSNames,lName);
          end;
        DerContextPrimitive+7:
          begin
          lAddress:=lItem.Bytes;
          if (Length(lAddress)<>4) and (Length(lAddress)<>16) then
            Malformed(Format(SErrIPAddress,[Length(lAddress)]));
          AddBytes(FIPAddresses,lAddress);
          end;
      end;
      end;
    end
  else if aOID=OIDSubjectKeyIdentifier then
    FSubjectKeyId:=R.Expect(DerOctetString).Bytes
  else if aOID=OIDAuthorityKeyIdentifier then
    begin
    lSeq:=R.Expect(DerSequence);
    if lSeq.Optional(DerContextPrimitive,lItem) then
      FAuthorityKeyId:=lItem.Bytes;
    end
  else if aOID=OIDNameConstraints then
    begin
    FHasNameConstraints:=True;
    lSeq:=R.Expect(DerSequence);
    if lSeq.Optional(DerContext,lTrees) then
      ReadSubtrees(lTrees,FPermitted);
    if lSeq.Optional(DerContext+1,lTrees) then
      ReadSubtrees(lTrees,FExcluded);
    lSeq.ExpectEnd;
    end
  else if (aOID=OIDCertificatePolicies) or (aOID=OIDPolicyMappings) or (aOID=OIDPolicyConstraints)
    or (aOID=OIDInhibitAnyPolicy) then
    Exit
  else
    begin
    if aCritical and (FUnknownCriticalExtension='') then
      FUnknownCriticalExtension:=aOID;
    Exit;
    end;
  R.ExpectEnd;
end;


function TTLSCertificate.IsSelfIssued: Boolean;

begin
  Result:=TLSSameBytes(FSubject,FIssuer);
end;


function TTLSCertificate.CanIssue(aCert: TTLSCertificate): Boolean;

begin
  Result:=TLSSameBytes(FSubject,aCert.Issuer);
  if Result and (Length(FSubjectKeyId)>0) and (Length(aCert.AuthorityKeyId)>0) then
    Result:=TLSSameBytes(FSubjectKeyId,aCert.AuthorityKeyId);
end;


function TTLSCertificate.CheckSignature(aIssuer: TTLSCertificate): Boolean;

var
  lHash: TTLSSignatureHash;
  lPadding: TTLSSignaturePadding;
  lKey: TTLSPublicKey;

begin
  lKey:=aIssuer.PublicKey;
  Result:=TLSCertificateSignatureAlgorithm(FSignatureAlgorithm,lHash,lPadding)
    and lKey.Verify(lHash,lPadding,FTBS,FSignature);
end;


function TTLSCertificate.ValidAt(aTime: TDateTime): Boolean;

begin
  Result:=(aTime>=FNotBefore) and (aTime<=FNotAfter);
end;


function TTLSCertificate.AllowsServerAuth: Boolean;

var
  lOID: String;

begin
  Result:=not FHasExtKeyUsage;
  for lOID in FExtKeyUsage do
    if (lOID=OIDServerAuth) or (lOID=OIDAnyExtendedKeyUsage) then
      Exit(True);
end;


function TTLSCertificate.MatchesHostName(const aHost: String; aAllowCommonName: Boolean): Boolean;

var
  lHost, lName: String;
  lAddress, lEntry: TBytes;

begin
  Result:=False;
  lHost:=NormalizeHost(aHost);
  if lHost='' then
    Exit;
  lAddress:=TLSParseIPAddress(lHost);
  if Length(lAddress)>0 then
    begin
    for lEntry in FIPAddresses do
      if TLSSameBytes(lEntry,lAddress) then
        Exit(True);
    Exit;
    end;
  for lName in FDNSNames do
    if TLSMatchDNSName(lName,lHost) then
      Exit(True);
  if aAllowCommonName and (Length(FDNSNames)=0) and (Length(FIPAddresses)=0) then
    for lName in FCommonNames do
      if TLSMatchDNSName(NormalizeHost(lName),lHost) then
        Exit(True);
end;


function TTLSCertificate.DNSNamePermitted(const aName: String): Boolean;

var
  lBase, lRest: String;

begin
  if Length(FPermitted.DNSNames)>0 then
    begin
    Result:=False;
    for lBase in FPermitted.DNSNames do
      if DNSInSubtree(aName,lBase) then
        Result:=True;
    if not Result then
      Exit;
    end;
  if Copy(aName,1,2)='*.' then
    lRest:=Copy(aName,3,MaxInt)
  else
    lRest:='';
  Result:=True;
  for lBase in FExcluded.DNSNames do
    if DNSInSubtree(aName,lBase) or ((lRest<>'') and DNSInSubtree(lBase,lRest) and (lBase[1]<>'.')
      and (Pos('.',lBase)=Length(lBase)-Length(lRest))) then
      Exit(False);
end;


function TTLSCertificate.IPAddressPermitted(const aAddress: TBytes): Boolean;

var
  lRange: TBytes;

begin
  if Length(FPermitted.IPRanges)>0 then
    begin
    Result:=False;
    for lRange in FPermitted.IPRanges do
      if IPInRange(aAddress,lRange) then
        Result:=True;
    if not Result then
      Exit;
    end;
  Result:=True;
  for lRange in FExcluded.IPRanges do
    if IPInRange(aAddress,lRange) then
      Exit(False);
end;


function TTLSCertificate.PermitsNames(aCert: TTLSCertificate; aUseCommonName: Boolean): Boolean;

var
  lName: String;
  lAddress: TBytes;

begin
  Result:=False;
  for lName in aCert.DNSNames do
    if not DNSNamePermitted(lName) then
      Exit;
  for lAddress in aCert.IPAddresses do
    if not IPAddressPermitted(lAddress) then
      Exit;
  if aUseCommonName and (Length(aCert.DNSNames)=0) and (Length(aCert.IPAddresses)=0) then
    for lName in aCert.CommonNames do
      begin
      lAddress:=TLSParseIPAddress(lName);
      if Length(lAddress)>0 then
        begin
        if not IPAddressPermitted(lAddress) then
          Exit;
        end
      else if not DNSNamePermitted(NormalizeHost(lName)) then
        Exit;
      end;
  Result:=True;
end;


function TTLSCertificate.DisplayName: String;

var
  I: Integer;

begin
  if Length(FCommonNames)>0 then
    Exit(FCommonNames[0]);
  Result:='serial ';
  for I:=0 to Length(FSerialNumber)-1 do
    Result:=Result+LowerCase(HexStr(FSerialNumber[I],2));
end;


{ TTLSTrustStore }

destructor TTLSTrustStore.Destroy;

begin
  Clear;
  inherited Destroy;
end;


procedure TTLSTrustStore.Clear;

var
  lCert: TTLSCertificate;

begin
  for lCert in FCertificates do
    lCert.Free;
  FCertificates:=nil;
end;


function TTLSTrustStore.GetCount: Integer;

begin
  Result:=Length(FCertificates);
end;


function TTLSTrustStore.GetCertificate(aIndex: Integer): TTLSCertificate;

begin
  Result:=FCertificates[aIndex];
end;


function TTLSTrustStore.Contains(const aData: TBytes): Boolean;

var
  lCert: TTLSCertificate;

begin
  for lCert in FCertificates do
    if TLSSameBytes(lCert.Data,aData) then
      Exit(True);
  Result:=False;
end;


procedure TTLSTrustStore.AddCertificate(const aData: TBytes);

var
  lCert: TTLSCertificate;
  lCount: Integer;

begin
  if Contains(aData) then
    Exit;
  lCert:=TTLSCertificate.Create(aData);
  lCount:=Length(FCertificates);
  SetLength(FCertificates,lCount+1);
  FCertificates[lCount]:=lCert;
end;


function TTLSTrustStore.AddCertificates(const aData: TBytes): Integer;

var
  lText: AnsiString;
  lList: TPemDERList;
  lCert: TBytes;
  R: TDerReader;

begin
  Result:=0;
  lText:=BytesToText(aData);
  if Pos('-----BEGIN',lText)>0 then
    begin
    lList:=PemLoadCertificates(lText);
    for lCert in lList do
      if AddIfValid(lCert) then
        Inc(Result);
    end
  else
    begin
    R.Init(aData);
    try
      while not R.AtEnd do
        begin
        AddCertificate(R.NextElement);
        Inc(Result);
        end;
    except
      on E: EDerError do
        raise ETLSError.CreateAlertFmt(TLSAlertBadCertificate,SErrMalformed,[E.Message]);
    end;
    end;
end;


function TTLSTrustStore.AddCertificatesFromFile(const aFileName: String): Integer;

var
  lStream: TFileStream;
  lData: TBytes;

begin
  lData:=nil;
  lStream:=TFileStream.Create(aFileName,fmOpenRead or fmShareDenyWrite);
  try
    SetLength(lData,lStream.Size);
    if Length(lData)>0 then
      lStream.ReadBuffer(lData[0],Length(lData));
  finally
    lStream.Free;
  end;
  Result:=AddCertificates(lData);
end;


function TTLSTrustStore.AddIfValid(const aData: TBytes): Boolean;

begin
  try
    AddCertificate(aData);
    Result:=True;
  except
    on E: ETLSError do
      Result:=False;
  end;
end;


procedure TTLSTrustStore.AddFileIfValid(const aFileName: String);

begin
  if not FileExists(aFileName) then
    Exit;
  try
    AddCertificatesFromFile(aFileName);
  except
    on E: ETLSError do
      ;
    on E: EStreamError do
      ;
    on E: EInOutError do
      ;
  end;
end;


function TTLSTrustStore.AddCertificatesFromDirectory(const aDirectory: String): Integer;

var
  lInfo: TSearchRec;
  lDir: String;
  lStart: Integer;

begin
  lStart:=Count;
  lDir:=IncludeTrailingPathDelimiter(aDirectory);
  if FindFirst(lDir+AllFilesMask,faAnyFile,lInfo)=0 then
    try
      repeat
        if (lInfo.Attr and faDirectory)=0 then
          AddFileIfValid(lDir+lInfo.Name);
      until FindNext(lInfo)<>0;
    finally
      FindClose(lInfo);
    end;
  Result:=Count-lStart;
end;


{$IFDEF TLS_WINDOWS_STORE}
// Add the certificates of the Windows ROOT system store to aStore.
procedure AddWindowsRootCertificates(aStore: TTLSTrustStore);

var
  lStore: Pointer;
  lContext: PCertContext;
  lData: TBytes;

begin
  lData:=nil;
  lStore:=CertOpenSystemStoreW(0,'ROOT');
  if lStore=nil then
    Exit;
  try
    lContext:=CertEnumCertificatesInStore(lStore,nil);
    while lContext<>nil do
      begin
      SetLength(lData,lContext^.cbCertEncoded);
      if Length(lData)>0 then
        begin
        Move(lContext^.pbCertEncoded^,lData[0],Length(lData));
        aStore.AddIfValid(lData);
        end;
      lContext:=CertEnumCertificatesInStore(lStore,lContext);
      end;
  finally
    CertCloseStore(lStore,0);
  end;
end;
{$ENDIF}


{$IFDEF TLS_KEYCHAIN_STORE}
// Add the system anchor certificates of the keychain to aStore.
procedure AddKeychainCertificates(aStore: TTLSTrustStore);

var
  lAnchors, lCFData: Pointer;
  lData: TBytes;
  I: Integer;

begin
  lData:=nil;
  lAnchors:=nil;
  if (SecTrustCopyAnchorCertificates(lAnchors)<>0) or (lAnchors=nil) then
    Exit;
  try
    for I:=0 to Integer(CFArrayGetCount(lAnchors))-1 do
      begin
      lCFData:=SecCertificateCopyData(CFArrayGetValueAtIndex(lAnchors,I));
      if lCFData=nil then
        Continue;
      try
        SetLength(lData,CFDataGetLength(lCFData));
        if Length(lData)>0 then
          begin
          Move(CFDataGetBytePtr(lCFData)^,lData[0],Length(lData));
          aStore.AddIfValid(lData);
          end;
      finally
        CFRelease(lCFData);
      end;
      end;
  finally
    CFRelease(lAnchors);
  end;
end;
{$ENDIF}


function TTLSTrustStore.AddSystemCertificates: Integer;

var
  lFile, lDirs, lName: String;
  lStart: Integer;

begin
  lStart:=Count;
  lFile:=GetEnvironmentVariable('SSL_CERT_FILE');
  lDirs:=GetEnvironmentVariable('SSL_CERT_DIR');
  if (lFile<>'') or (lDirs<>'') then
    begin
    if lFile<>'' then
      AddFileIfValid(lFile);
    for lName in lDirs.Split([PathSeparator]) do
      if lName<>'' then
        AddCertificatesFromDirectory(lName);
    Exit(Count-lStart);
    end;
{$IFDEF TLS_WINDOWS_STORE}
  AddWindowsRootCertificates(Self);
{$ELSE}
{$IFDEF TLS_KEYCHAIN_STORE}
  AddKeychainCertificates(Self);
  if Count>lStart then
    Exit(Count-lStart);
{$ENDIF}
  for lName in SystemCertificateFiles do
    begin
    AddFileIfValid(lName);
    if Count>lStart then
      Exit(Count-lStart);
    end;
  for lName in SystemCertificateDirectories do
    begin
    AddCertificatesFromDirectory(lName);
    if Count>lStart then
      Exit(Count-lStart);
    end;
{$ENDIF}
  Result:=Count-lStart;
end;


function TLSSystemTrustStore: TTLSTrustStore;

var
  lStore: TTLSTrustStore;

begin
{$IFDEF FPC_HAS_FEATURE_THREADING}
  EnterCriticalSection(SystemStoreLock);
{$ENDIF FPC_HAS_FEATURE_THREADING}
  try
    if SystemStore=nil then
      begin
      lStore:=TTLSTrustStore.Create;
      try
        lStore.AddSystemCertificates;
      except
        lStore.Free;
        raise;
      end;
      SystemStore:=lStore;
      end;
    Result:=SystemStore;
  finally
{$IFDEF FPC_HAS_FEATURE_THREADING}
    LeaveCriticalSection(SystemStoreLock);
{$ENDIF FPC_HAS_FEATURE_THREADING}
  end;
end;


{ TTLSX509Verifier }

constructor TTLSX509Verifier.Create;

begin
  inherited Create;
  FTrustStore:=TTLSTrustStore.Create;
  FOwnsTrustStore:=True;
  FCheckHostName:=True;
  FMaxIntermediates:=8;
  FMinRSABits:=2048;
end;


destructor TTLSX509Verifier.Destroy;

begin
  if FOwnsTrustStore then
    FTrustStore.Free;
  inherited Destroy;
end;


procedure TTLSX509Verifier.SetTrustStore(aValue: TTLSTrustStore);

begin
  if aValue=FTrustStore then
    Exit;
  if FOwnsTrustStore then
    FTrustStore.Free;
  FTrustStore:=aValue;
  FOwnsTrustStore:=False;
end;


procedure TTLSX509Verifier.VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String);

var
  lCerts, lPath: array of TTLSCertificate;
  lUsed: array of Boolean;
  lNow: TDateTime;
  lAlert: Byte;
  lError: String;
  I: Integer;

  // Record the first validation failure.
  procedure Reject(aAlert: Byte; const aMessage: String);

  begin
    if lError='' then
      begin
      lAlert:=aAlert;
      lError:=aMessage;
      end;
  end;

  // Number of certificates of lPath[1..aTop] that are not self-issued.
  function IntermediatesBelow(aTop: Integer): Integer;

  var
    K: Integer;

  begin
    Result:=0;
    for K:=1 to aTop do
      if not lPath[K].IsSelfIssued then
        Inc(Result);
  end;

  // True when aIssuer permits the names of lPath[0..aCount-1].
  function NamesPermitted(aIssuer: TTLSCertificate; aCount: Integer): Boolean;

  var
    K: Integer;

  begin
    Result:=True;
    if aIssuer.HasNameConstraints then
      for K:=0 to aCount-1 do
        if not aIssuer.PermitsNames(lPath[K],(K=0) and FAllowCommonName) then
          begin
          Reject(TLSAlertBadCertificate,Format(SErrNameConstraints,[lPath[K].DisplayName,aIssuer.DisplayName]));
          Exit(False);
          end;
  end;

  // Validate lPath[0..aCount-1], issued by aAnchor, or the server certificate alone when aAnchor is nil.
  function CheckPath(aAnchor: TTLSCertificate; aCount: Integer): Boolean;

  var
    J: Integer;
    lCert: TTLSCertificate;

  begin
    Result:=False;
    for J:=0 to aCount-1 do
      begin
      lCert:=lPath[J];
      if not lCert.ValidAt(lNow) then
        begin
        Reject(TLSAlertCertificateExpired,Format(SErrValidity,[lCert.DisplayName]));
        Exit;
        end;
      if lCert.UnknownCriticalExtension<>'' then
        begin
        Reject(TLSAlertUnsupportedCertificate,Format(SErrCriticalExtension,[lCert.DisplayName,
          lCert.UnknownCriticalExtension]));
        Exit;
        end;
      if (lCert.PublicKey.KeyType=tpkRSA) and (lCert.PublicKey.KeyBits<FMinRSABits) then
        begin
        Reject(TLSAlertInsufficientSecurity,Format(SErrRSAKeySize,[lCert.DisplayName,lCert.PublicKey.KeyBits,
          FMinRSABits]));
        Exit;
        end;
      if not lCert.AllowsServerAuth then
        begin
        Reject(TLSAlertBadCertificate,Format(SErrServerAuth,[lCert.DisplayName]));
        Exit;
        end;
      if J=0 then
        begin
        if lCert.HasKeyUsage and not (tkuDigitalSignature in lCert.KeyUsage) then
          begin
          Reject(TLSAlertBadCertificate,Format(SErrLeafKeyUsage,[lCert.DisplayName]));
          Exit;
          end;
        end
      else
        begin
        if not lCert.IsCA then
          begin
          Reject(TLSAlertBadCertificate,Format(SErrNotCA,[lCert.DisplayName]));
          Exit;
          end;
        if lCert.HasKeyUsage and not (tkuKeyCertSign in lCert.KeyUsage) then
          begin
          Reject(TLSAlertBadCertificate,Format(SErrCertSign,[lCert.DisplayName]));
          Exit;
          end;
        if (lCert.PathLength>=0) and (IntermediatesBelow(J-1)>lCert.PathLength) then
          begin
          Reject(TLSAlertBadCertificate,Format(SErrPathLength,[lCert.DisplayName]));
          Exit;
          end;
        if not NamesPermitted(lCert,J) then
          Exit;
        end;
      end;
    if aAnchor<>nil then
      begin
      if (aAnchor.PathLength>=0) and (IntermediatesBelow(aCount-1)>aAnchor.PathLength) then
        begin
        Reject(TLSAlertBadCertificate,Format(SErrPathLength,[aAnchor.DisplayName]));
        Exit;
        end;
      if not NamesPermitted(aAnchor,aCount) then
        Exit;
      end;
    Result:=True;
  end;

  // Complete the path ending in aCert, the last certificate of lPath, to a trust anchor.
  function Search(aCert: TTLSCertificate): Boolean;

  var
    J, lCount: Integer;
    lAnchor: TTLSCertificate;

  begin
    lCount:=Length(lPath);
    if FTrustStore<>nil then
      begin
      if FTrustStore.Contains(aCert.Data) then
        begin
        if lCount=1 then
          Exit(CheckPath(nil,1));
        Exit(CheckPath(aCert,lCount-1));
        end;
      for J:=0 to FTrustStore.Count-1 do
        begin
        lAnchor:=FTrustStore[J];
        if lAnchor.CanIssue(aCert) and aCert.CheckSignature(lAnchor) and CheckPath(lAnchor,lCount) then
          Exit(True);
        end;
      end;
    Result:=False;
    if lCount>FMaxIntermediates then
      Exit;
    for J:=1 to Length(lCerts)-1 do
      if not lUsed[J] and lCerts[J].CanIssue(aCert) and aCert.CheckSignature(lCerts[J]) then
        begin
        lUsed[J]:=True;
        SetLength(lPath,lCount+1);
        lPath[lCount]:=lCerts[J];
        if Search(lCerts[J]) then
          Exit(True);
        SetLength(lPath,lCount);
        lUsed[J]:=False;
        end;
  end;

begin
  lCerts:=nil;
  lUsed:=nil;
  lPath:=nil;
  lAlert:=TLSAlertUnknownCA;
  lError:='';
  SetLength(lCerts,Length(aChain));
  SetLength(lUsed,Length(aChain));
  try
    for I:=0 to Length(aChain)-1 do
      lCerts[I]:=TTLSCertificate.Create(aChain[I]);
    if Length(lCerts)=0 then
      raise ETLSError.CreateAlertFmt(TLSAlertBadCertificate,SErrMalformed,['']);
    if FCheckHostName then
      begin
      if aHostName='' then
        raise ETLSError.CreateAlert(TLSAlertBadCertificate,SErrNoHostName);
      if not lCerts[0].MatchesHostName(aHostName,FAllowCommonName) then
        raise ETLSError.CreateAlertFmt(TLSAlertBadCertificate,SErrHostName,[lCerts[0].DisplayName,aHostName]);
      end;
    if FVerificationTime<>0 then
      lNow:=FVerificationTime
    else
      lNow:=LocalTimeToUniversal(Now);
    SetLength(lPath,1);
    lPath[0]:=lCerts[0];
    lUsed[0]:=True;
    if not Search(lCerts[0]) then
      begin
      if lError='' then
        lError:=Format(SErrUnknownCA,[lCerts[0].DisplayName]);
      raise ETLSError.CreateAlert(lAlert,lError);
      end;
  finally
    for I:=0 to Length(lCerts)-1 do
      lCerts[I].Free;
  end;
end;


initialization
{$IFDEF FPC_HAS_FEATURE_THREADING}
  InitCriticalSection(SystemStoreLock);
{$ENDIF FPC_HAS_FEATURE_THREADING}
finalization
  FreeAndNil(SystemStore);
{$IFDEF FPC_HAS_FEATURE_THREADING}
  DoneCriticalSection(SystemStoreLock);
{$ENDIF FPC_HAS_FEATURE_THREADING}
end.
