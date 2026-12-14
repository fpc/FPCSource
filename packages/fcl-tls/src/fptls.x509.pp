{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    Self-signed X.509 v3 server certificate generator with an EC P-256 key.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.X509;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Net.Sslbase, System.Hash.Utils, System.Hash.Tls.Kdf, System.Hash.Ecc,
  System.Hash.Ecdsa, FpTls.Types, FpTls.Der;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, sslbase, fphashutils, fptlskdf, fpecc, fpecdsa, FpTls.Types, FpTls.Der;
{$ENDIF FPC_DOTTEDUNITS}

type
  ETLSX509 = class(Exception);

  // Generator of a self-signed EC P-256 certificate signed with ecdsa-with-SHA256. KeySize is ignored.
  // The certificate is DER; the private key is an unencrypted PKCS#8 DER key.
  TTLSX509Certificate = class(TX509Certificate)
  public
    // New key pair and certificate. Version 3 adds basicConstraints, keyUsage, extKeyUsage and subjectAltName.
    function CreateCertificateAndKey: TCertAndKey; override;
  end;

// subjectAltName entries for aHost: DNS name, IPv4 or IPv6 address; localhost and 127.0.0.1 and ::1 when empty.
function TLSSubjectAltName(const aHost: String): TBytes;

implementation

resourcestring
  SErrKeyGeneration = 'EC key generation failed';
  SErrSign = 'Signing the certificate failed';


function TLSSubjectAltName(const aHost: String): TBytes;

var
  lAddress: TBytes;

begin
  if (aHost='') or SameText(aHost,'localhost') then
    Result:=Concat(DerString(DerContextPrimitive+2,'localhost'),DerEncode(DerContextPrimitive+7,[127,0,0,1]),
      DerEncode(DerContextPrimitive+7,[0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,1]))
  else
    begin
    lAddress:=TLSParseIPAddress(aHost);
    if Length(lAddress)>0 then
      Result:=DerEncode(DerContextPrimitive+7,lAddress)
    else
      Result:=DerString(DerContextPrimitive+2,AnsiString(aHost));
    end;
  Result:=DerSeq([Result]);
end;


// Name with the non-empty attributes aCountry, aOrganization and aCommonName.
function EncodeName(const aCountry, aOrganization, aCommonName: String): TBytes;

  function Attribute(const aOID: String; aTag: Byte; const aValue: String): TBytes;

  begin
    Result:=DerConstructed(DerSet,[DerSeq([DerEncodeOID(aOID),DerString(aTag,UTF8Encode(aValue))])]);
  end;

begin
  Result:=nil;
  if aCountry<>'' then
    Result:=Concat(Result,Attribute(OIDCountryName,DerPrintableString,aCountry));
  if aOrganization<>'' then
    Result:=Concat(Result,Attribute(OIDOrganizationName,DerUTF8String,aOrganization));
  Result:=Concat(Result,Attribute(OIDCommonName,DerUTF8String,aCommonName));
  Result:=DerEncode(DerSequence,Result);
end;


// Extension aOID with value aValue, marked critical when aCritical.
function EncodeExtension(const aOID: String; aCritical: Boolean; const aValue: TBytes): TBytes;

begin
  if aCritical then
    Result:=DerSeq([DerEncodeOID(aOID),DerEncode(DerBoolean,[$FF]),DerEncode(DerOctetString,aValue)])
  else
    Result:=DerSeq([DerEncodeOID(aOID),DerEncode(DerOctetString,aValue)]);
end;


{ TTLSX509Certificate }

function TTLSX509Certificate.CreateCertificateAndKey: TCertAndKey;

var
  lPublic: TEccPublicKey;
  lPrivate: TEccPrivateKey;
  lPoint, lSerial, lVersion, lName, lAlgorithm, lKeyInfo, lExtensions, lTBS, lHash: TBytes;
  lKeyBytes, lKeyOctets, lECKey, lECKeyOctets: TBytes;
  lEccHash: TEccHash;
  lSignature: TEccSignature;
  lCommonName: String;

  // Zero the contents of aData.
  procedure Wipe(var aData: TBytes);

  begin
    if Length(aData)>0 then
      FillChar(aData[0],Length(aData),0);
  end;

begin
  Result:=Default(TCertAndKey);
  lKeyBytes:=nil;
  lKeyOctets:=nil;
  lECKey:=nil;
  lECKeyOctets:=nil;
  if not EccMakeKey(lPublic,lPrivate) then
    raise ETLSX509.Create(SErrKeyGeneration);
  try
    lPoint:=nil;
    SetLength(lPoint,1+2*ECC_BYTES);
    if not EccExportX963(lPublic,PByteBuffer(PByte(lPoint)),Length(lPoint)) then
      raise ETLSX509.Create(SErrKeyGeneration);
    if Serial<>0 then
      lSerial:=DerSmallInt(GetRealSerial)
    else
      begin
      lSerial:=SecureRandomBytes(16);
      lSerial[0]:=(lSerial[0] and $7F) or $40;
      lSerial:=DerUnsigned(lSerial);
      end;
    lCommonName:=CommonName;
    if lCommonName='' then
      lCommonName:=HostName;
    if lCommonName='' then
      lCommonName:='localhost';
    lName:=EncodeName(Country,Organization,lCommonName);
    lAlgorithm:=DerSeq([DerEncodeOID(OIDECDSAWithSHA256)]);
    lKeyInfo:=DerSeq([DerSeq([DerEncodeOID(OIDECPublicKey),DerEncodeOID(OIDSecp256r1)]),DerBits(lPoint)]);
    if Version>=3 then
      lExtensions:=DerConstructed(DerContext+3,[DerSeq([
        EncodeExtension(OIDBasicConstraints,True,DerSeq([])),
        EncodeExtension(OIDKeyUsage,True,DerEncode(DerBitString,[7,$80])),
        EncodeExtension(OIDExtKeyUsage,False,DerSeq([DerEncodeOID(OIDServerAuth)])),
        EncodeExtension(OIDSubjectAltName,False,TLSSubjectAltName(HostName))])])
    else
      lExtensions:=nil;
    if Version>1 then
      lVersion:=DerConstructed(DerContext,[DerSmallInt(Version-1)])
    else
      lVersion:=nil;
    lTBS:=DerSeq([lVersion,lSerial,lAlgorithm,lName,
      DerSeq([DerTime(LocalTimeToUniversal(ValidFrom)),DerTime(LocalTimeToUniversal(ValidTo))]),lName,lKeyInfo,
      lExtensions]);
    lHash:=TTLS.Hash(thaSHA256,lTBS);
    Move(lHash[0],lEccHash[0],SizeOf(lEccHash));
    if not EcdsaSign(lPrivate,lEccHash,lSignature) then
      raise ETLSX509.Create(SErrSign);
    Result.Certificate:=DerSeq([lTBS,lAlgorithm,DerBits(TECDSA.SignatureToDER(lSignature))]);
    lKeyBytes:=BytesFromVar(@lPrivate,SizeOf(lPrivate));
    lKeyOctets:=DerEncode(DerOctetString,lKeyBytes);
    lECKey:=DerSeq([DerSmallInt(1),lKeyOctets,DerConstructed(DerContext+1,[DerBits(lPoint)])]);
    lECKeyOctets:=DerEncode(DerOctetString,lECKey);
    Result.PrivateKey:=DerSeq([DerSmallInt(0),DerSeq([DerEncodeOID(OIDECPublicKey),DerEncodeOID(OIDSecp256r1)]),
      lECKeyOctets]);
  finally
    FillChar(lPrivate,SizeOf(lPrivate),0);
    Wipe(lKeyBytes);
    Wipe(lKeyOctets);
    Wipe(lECKey);
    Wipe(lECKeyOctets);
  end;
end;


end.
