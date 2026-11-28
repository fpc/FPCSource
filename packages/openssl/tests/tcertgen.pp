{ TOpenSSLX509Certificate.CreateCertificateAndKey: X.509 version 3 signed with SHA-256, random or given serial,
  subjectAltName for the host name, basicConstraints and keyUsage; version 1 without extensions; the key size,
  and ESSL for a key size OpenSSL refuses. Exit code is the number of failed checks. }
program tcertgen;

{$mode objfpc}{$H+}

uses
  Classes, SysUtils, dynlibs, ctypes, sslbase, openssl, fpopenssl;

const
  NID_sha256WithRSAEncryption = 668;

type
  Td2i_X509 = function(a: Pointer; pp: PPByte; len: clong): Pointer; cdecl;
  TX509Long = function(x: Pointer): clong; cdecl;
  TX509Int = function(x: Pointer): cint; cdecl;
  TX509Ptr = function(x: Pointer): Pointer; cdecl;
  TX509Free = procedure(x: Pointer); cdecl;
  TAsn1IntegerCmp = function(a, b: Pointer): cint; cdecl;
  TX509CheckHost = function(x: Pointer; chk: PAnsiChar; chklen: csize_t; flags: cuint; peername: PPAnsiChar): cint; cdecl;
  TX509CheckIP = function(x: Pointer; address: PAnsiChar; flags: cuint): cint; cdecl;
  TX509GetExtByNID = function(x: Pointer; nid, lastpos: cint): cint; cdecl;

var
  gFailures: Integer;
  d2i_X509: Td2i_X509;
  X509_get_version: TX509Long;
  X509_get_signature_nid: TX509Int;
  X509_get_serialNumber: TX509Ptr;
  X509_free: TX509Free;
  ASN1_INTEGER_cmp: TAsn1IntegerCmp;
  X509_check_host: TX509CheckHost;
  X509_check_ip_asc: TX509CheckIP;
  X509_get_ext_by_NID: TX509GetExtByNID;
  X509_get_pubkey: TX509Ptr;
  EVP_PKEY_bits: TX509Int;
  EVP_PKEY_free: TX509Free;


// Records the outcome of one check
procedure Check(aOK: Boolean; const aMessage: String);

begin
  if aOK then
    Writeln('ok    ',aMessage)
  else
    begin
    Writeln('FAIL  ',aMessage);
    Inc(gFailures);
    end;
end;


// Looks up aName in libcrypto; halts when it is missing
function CryptoProc(const aName: String): Pointer;

begin
  Result:=GetProcedureAddress(SSLUtilHandle,aName);
  if Result=nil then
    begin
    Writeln('libcrypto has no ',aName);
    Halt(1);
    end;
end;


// Parsed certificate generated with host name aHost, version aVersion (0 for the default) and serial aSerial
function Generate(const aHost: String; aVersion, aSerial: Integer): Pointer;

var
  lGen: TOpenSSLX509Certificate;
  lCertAndKey: TCertAndKey;
  lData: PByte;

begin
  lGen:=TOpenSSLX509Certificate.Create;
  try
    lGen.HostName:=aHost;
    lGen.Version:=aVersion;
    lGen.Serial:=aSerial;
    lCertAndKey:=lGen.CreateCertificateAndKey;
  finally
    lGen.Free;
  end;
  lData:=PByte(lCertAndKey.Certificate);
  Result:=d2i_X509(nil,@lData,Length(lCertAndKey.Certificate));
  if Result=nil then
    begin
    Writeln('generated certificate for ',aHost,' does not parse');
    Halt(1);
    end;
end;


// Number of bits of the public key in a certificate generated with key size aKeySize; -1 when ESSL is raised
function GeneratedKeyBits(aKeySize: Integer): Integer;

var
  lGen: TOpenSSLX509Certificate;
  lCertAndKey: TCertAndKey;
  lData: PByte;
  lCert, lKey: Pointer;

begin
  lGen:=TOpenSSLX509Certificate.Create;
  try
    lGen.KeySize:=aKeySize;
    try
      lCertAndKey:=lGen.CreateCertificateAndKey;
    except
      on ESSL do
        Exit(-1);
    end;
  finally
    lGen.Free;
  end;
  lData:=PByte(lCertAndKey.Certificate);
  lCert:=d2i_X509(nil,@lData,Length(lCertAndKey.Certificate));
  lKey:=X509_get_pubkey(lCert);
  Result:=EVP_PKEY_bits(lKey);
  EVP_PKEY_free(lKey);
  X509_free(lCert);
end;


var
  lFirst, lSecond, lIP, lV1, lFixed: Pointer;
  lName: AnsiString;
  lBits: Integer;

begin
  if not InitSSLInterface then
    begin
    Writeln('OpenSSL not available');
    Halt(1);
    end;
  d2i_X509:=Td2i_X509(CryptoProc('d2i_X509'));
  X509_get_version:=TX509Long(CryptoProc('X509_get_version'));
  X509_get_signature_nid:=TX509Int(CryptoProc('X509_get_signature_nid'));
  X509_get_serialNumber:=TX509Ptr(CryptoProc('X509_get_serialNumber'));
  X509_free:=TX509Free(CryptoProc('X509_free'));
  ASN1_INTEGER_cmp:=TAsn1IntegerCmp(CryptoProc('ASN1_INTEGER_cmp'));
  X509_check_host:=TX509CheckHost(CryptoProc('X509_check_host'));
  X509_check_ip_asc:=TX509CheckIP(CryptoProc('X509_check_ip_asc'));
  X509_get_ext_by_NID:=TX509GetExtByNID(CryptoProc('X509_get_ext_by_NID'));
  X509_get_pubkey:=TX509Ptr(CryptoProc('X509_get_pubkey'));
  EVP_PKEY_bits:=TX509Int(GetProcedureAddress(SSLUtilHandle,'EVP_PKEY_get_bits'));
  if not Assigned(EVP_PKEY_bits) then
    EVP_PKEY_bits:=TX509Int(CryptoProc('EVP_PKEY_bits'));
  EVP_PKEY_free:=TX509Free(CryptoProc('EVP_PKEY_free'));

  lFirst:=Generate('localhost',0,0);
  lSecond:=Generate('localhost',0,0);
  lIP:=Generate('192.0.2.7',0,0);
  lV1:=Generate('localhost',1,0);
  lFixed:=Generate('localhost',0,12345);
  try
    Check(X509_get_version(lFirst)=2,'default version is X.509 v3');
    Check(X509_get_signature_nid(lFirst)=NID_sha256WithRSAEncryption,'signed with sha256WithRSAEncryption');
    Check(ASN1_INTEGER_cmp(X509_get_serialNumber(lFirst),X509_get_serialNumber(lSecond))<>0,
          'two certificates have different serial numbers');
    Check(X509_get_ext_by_NID(lFirst,NID_basic_constraints,-1)>=0,'basicConstraints present');
    Check(X509_get_ext_by_NID(lFirst,NID_key_usage,-1)>=0,'keyUsage present');
    Check(X509_get_ext_by_NID(lFirst,NID_subject_alt_name,-1)>=0,'subjectAltName present');
    lName:='localhost';
    Check(X509_check_host(lFirst,PAnsiChar(lName),Length(lName),0,nil)=1,'valid for host localhost');
    Check(X509_check_ip_asc(lFirst,'127.0.0.1',0)=1,'valid for IP address 127.0.0.1');
    Check(X509_check_ip_asc(lFirst,'::1',0)=1,'valid for IP address ::1');
    lName:='example.org';
    Check(X509_check_host(lFirst,PAnsiChar(lName),Length(lName),0,nil)=0,'not valid for host example.org');
    Check(X509_check_ip_asc(lIP,'192.0.2.7',0)=1,'host name 192.0.2.7 gives an IP address entry');
    Check(X509_get_version(lV1)=0,'Version 1 gives an X.509 v1 certificate');
    Check(X509_get_ext_by_NID(lV1,NID_subject_alt_name,-1)<0,'X.509 v1 certificate has no extensions');
    Check(Asn1IntegerGet(X509_get_serialNumber(lFixed))=12345,'Serial 12345 is used');
  finally
    X509_free(lFirst);
    X509_free(lSecond);
    X509_free(lIP);
    X509_free(lV1);
    X509_free(lFixed);
  end;
  lBits:=GeneratedKeyBits(0);
  Check(lBits=2048,'default key size is 2048 bits (got '+IntToStr(lBits)+')');
  lBits:=GeneratedKeyBits(3072);
  Check(lBits=3072,'KeySize 3072 gives a 3072-bit key (got '+IntToStr(lBits)+')');
  lBits:=GeneratedKeyBits(256);
  Check(lBits=-1,'KeySize 256 raises ESSL (got '+IntToStr(lBits)+')');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
