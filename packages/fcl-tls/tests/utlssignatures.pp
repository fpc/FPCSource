{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Certificate public keys and signature verification of FpTls.Signatures, on self-signed test certificates.
}
unit utlssignatures;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, fppem, FpTls.Consts, FpTls.Types, FpTls.Der, FpTls.Signatures,
  utlscredentials;

type

  { TTestTLSSignatures }

  TTestTLSSignatures = class(TTestCase)
  private
    procedure LoadCertificate(const aPEM: AnsiString; out aKey: TTLSPublicKey; out aTBS, aSignature: TBytes);
  published
    procedure TestRSAPkcs1CertificateSignature;
    procedure TestECDSAP256CertificateSignature;
    procedure TestECDSAP384CertificateSignature;
    procedure TestTamperedContent;
    procedure TestKeyBits;
    procedure TestSupportsScheme;
    procedure TestSchemeParameters;
    procedure TestUnsupportedAlgorithm;
    procedure TestMalformedSignature;
  end;

implementation


procedure TTestTLSSignatures.LoadCertificate(const aPEM: AnsiString; out aKey: TTLSPublicKey;
  out aTBS, aSignature: TBytes);

var
  lCert: TBytes;
  R, lSeq, lBits: TDerReader;

begin
  lCert:=PemToDER(aPEM,'-----BEGIN CERTIFICATE-----','-----END CERTIFICATE-----');
  aKey.LoadFromCertificate(lCert);
  R.Init(lCert);
  lSeq:=R.Expect(DerSequence);
  aTBS:=lSeq.NextElement;
  lSeq.Expect(DerSequence);
  lBits:=lSeq.Expect(DerBitString);
  aSignature:=lBits.Bytes;
  aSignature:=Copy(aSignature,1,Length(aSignature)-1);
end;


procedure TTestTLSSignatures.TestRSAPkcs1CertificateSignature;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(RSACert,lKey,lTBS,lSignature);
  AssertTrue('RSA key',lKey.KeyType=tpkRSA);
  AssertTrue('sha256WithRSAEncryption verifies',lKey.Verify(tshSHA256,tspPKCS1,lTBS,lSignature));
  AssertTrue('rsa_pkcs1_sha256 scheme verifies',lKey.VerifyScheme(TLSSigRsaPkcs1Sha256,lTBS,lSignature));
  AssertFalse('Not with SHA-384',lKey.Verify(tshSHA384,tspPKCS1,lTBS,lSignature));
  AssertFalse('Not as PSS',lKey.Verify(tshSHA256,tspPSS,lTBS,lSignature));
end;


procedure TTestTLSSignatures.TestECDSAP256CertificateSignature;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(ECCert,lKey,lTBS,lSignature);
  AssertTrue('P-256 key',lKey.KeyType=tpkEcP256);
  AssertTrue('ecdsa-with-SHA256 verifies',lKey.Verify(tshSHA256,tspECDSA,lTBS,lSignature));
  AssertTrue('ecdsa_secp256r1_sha256 scheme verifies',lKey.VerifyScheme(TLSSigEcdsaSecp256r1Sha256,lTBS,lSignature));
  AssertFalse('Not with SHA-384',lKey.Verify(tshSHA384,tspECDSA,lTBS,lSignature));
end;


procedure TTestTLSSignatures.TestECDSAP384CertificateSignature;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(P384Cert,lKey,lTBS,lSignature);
  AssertTrue('P-384 key',lKey.KeyType=tpkEcP384);
  AssertTrue('ecdsa-with-SHA384 verifies',lKey.Verify(tshSHA384,tspECDSA,lTBS,lSignature));
  AssertFalse('Not with SHA-256',lKey.Verify(tshSHA256,tspECDSA,lTBS,lSignature));
end;


procedure TTestTLSSignatures.TestTamperedContent;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(RSACert,lKey,lTBS,lSignature);
  lTBS[20]:=lTBS[20] xor 1;
  AssertFalse('Changed RSA content',lKey.Verify(tshSHA256,tspPKCS1,lTBS,lSignature));
  LoadCertificate(ECCert,lKey,lTBS,lSignature);
  lTBS[20]:=lTBS[20] xor 1;
  AssertFalse('Changed EC content',lKey.Verify(tshSHA256,tspECDSA,lTBS,lSignature));
end;


procedure TTestTLSSignatures.TestKeyBits;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(RSACert,lKey,lTBS,lSignature);
  AssertEquals('RSA-2048',2048,lKey.KeyBits);
  LoadCertificate(ECCert,lKey,lTBS,lSignature);
  AssertEquals('P-256',256,lKey.KeyBits);
  LoadCertificate(P384Cert,lKey,lTBS,lSignature);
  AssertEquals('P-384',384,lKey.KeyBits);
end;


procedure TTestTLSSignatures.TestSupportsScheme;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(RSACert,lKey,lTBS,lSignature);
  AssertTrue('RSA: PSS',lKey.SupportsScheme(TLSSigRsaPssRsaeSha384));
  AssertTrue('RSA: PKCS#1',lKey.SupportsScheme(TLSSigRsaPkcs1Sha512));
  AssertFalse('RSA: no ECDSA',lKey.SupportsScheme(TLSSigEcdsaSecp256r1Sha256));
  LoadCertificate(ECCert,lKey,lTBS,lSignature);
  AssertTrue('P-256: own scheme',lKey.SupportsScheme(TLSSigEcdsaSecp256r1Sha256));
  AssertFalse('P-256: no P-384 scheme',lKey.SupportsScheme(TLSSigEcdsaSecp384r1Sha384));
  AssertFalse('P-256: no RSA',lKey.SupportsScheme(TLSSigRsaPssRsaeSha256));
  AssertFalse('Unknown scheme',lKey.SupportsScheme($0807));
end;


procedure TTestTLSSignatures.TestSchemeParameters;

var
  lHash: TTLSSignatureHash;
  lPadding: TTLSSignaturePadding;

begin
  AssertTrue('rsa_pss_rsae_sha512',TLSSchemeParameters(TLSSigRsaPssRsaeSha512,lHash,lPadding));
  AssertTrue('SHA-512',lHash=tshSHA512);
  AssertTrue('PSS',lPadding=tspPSS);
  AssertFalse('ed25519 unsupported',TLSSchemeParameters($0807,lHash,lPadding));
  AssertTrue('ECDSA signs handshakes',TLSHandshakeScheme(TLSSigEcdsaSecp384r1Sha384));
  AssertTrue('RSA-PSS signs handshakes',TLSHandshakeScheme(TLSSigRsaPssRsaeSha256));
  AssertFalse('PKCS#1 does not sign handshakes',TLSHandshakeScheme(TLSSigRsaPkcs1Sha256));
end;


procedure TTestTLSSignatures.TestUnsupportedAlgorithm;

var
  lKey: TTLSPublicKey;
  lInfo, lZero: TBytes;

begin
  lZero:=nil;
  SetLength(lZero,32);
  lInfo:=DerSeq([DerSeq([DerEncodeOID('1.3.101.112')]),DerBits(lZero)]);
  lKey.LoadSubjectPublicKeyInfo(lInfo);
  AssertTrue('Ed25519 is not supported',lKey.KeyType=tpkNone);
  AssertFalse('No scheme for an unsupported key',lKey.SupportsScheme(TLSSigEcdsaSecp256r1Sha256));
  AssertFalse('No verification for an unsupported key',lKey.Verify(tshSHA256,tspECDSA,lZero,lZero));
end;


procedure TTestTLSSignatures.TestMalformedSignature;

var
  lKey: TTLSPublicKey;
  lTBS, lSignature: TBytes;

begin
  LoadCertificate(ECCert,lKey,lTBS,lSignature);
  AssertFalse('Truncated ECDSA signature',lKey.Verify(tshSHA256,tspECDSA,lTBS,Copy(lSignature,0,10)));
  LoadCertificate(RSACert,lKey,lTBS,lSignature);
  AssertFalse('Truncated RSA signature',lKey.Verify(tshSHA256,tspPKCS1,lTBS,Copy(lSignature,0,100)));
  AssertFalse('Truncated PSS signature',lKey.Verify(tshSHA256,tspPSS,lTBS,Copy(lSignature,0,100)));
end;


initialization
  RegisterTests([TTestTLSSignatures]);
end.
