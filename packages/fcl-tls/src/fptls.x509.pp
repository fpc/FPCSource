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
  System.Hash.Ecdsa, FpTls.Der;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, sslbase, fphashutils, fptlskdf, fpecc, fpecdsa, FpTls.Der;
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
// 4 bytes for an IPv4 or 16 bytes for an IPv6 address in aText; empty when aText is not an address.
function TLSParseIPAddress(const aText: String): TBytes;

implementation

resourcestring
  SErrKeyGeneration = 'EC key generation failed';
  SErrSign = 'Signing the certificate failed';

// IPv4 address in aText as 4 bytes; False when aText is not a dotted quad.
function ParseIPv4(const aText: String; out aBytes: TBytes): Boolean;

var
  lParts: TStringArray;
  lValue, I: Integer;

begin
  aBytes:=nil;
  lParts:=aText.Split(['.']);
  Result:=Length(lParts)=4;
  if not Result then
    Exit;
  SetLength(aBytes,4);
  for I:=0 to 3 do
    begin
    Result:=(Length(lParts[I])>=1) and (Length(lParts[I])<=3) and TryStrToInt(lParts[I],lValue) and (lValue>=0) and (lValue<=255)
      and (lParts[I][1] in ['0'..'9']);
    if not Result then
      begin
      aBytes:=nil;
      Exit;
      end;
    aBytes[I]:=lValue;
    end;
end;


// IPv6 address in aText as 16 bytes; False when aText is not an IPv6 address.
function ParseIPv6(const aText: String; out aBytes: TBytes): Boolean;

var
  lHead, lTail: TStringArray;
  lGap, I, lValue, lCount: Integer;
  lWords: array[0..7] of Word;

  function ParseGroups(const aGroups: TStringArray; aFirst: Integer): Boolean;

  var
    J: Integer;

  begin
    Result:=True;
    for J:=0 to Length(aGroups)-1 do
      begin
      Result:=(Length(aGroups[J])>=1) and (Length(aGroups[J])<=4) and TryStrToInt('$'+aGroups[J],lValue);
      if not Result then
        Exit;
      lWords[aFirst+J]:=lValue;
      end;
  end;

begin
  aBytes:=nil;
  FillChar(lWords,SizeOf(lWords),0);
  lGap:=Pos('::',aText);
  if lGap>0 then
    begin
    if Pos('::',aText,lGap+1)>0 then
      Exit(False);
    lHead:=nil;
    lTail:=nil;
    if lGap>1 then
      lHead:=Copy(aText,1,lGap-1).Split([':']);
    if lGap+2<=Length(aText) then
      lTail:=Copy(aText,lGap+2,MaxInt).Split([':']);
    lCount:=Length(lHead)+Length(lTail);
    Result:=(lCount<=7) and ParseGroups(lHead,0) and ParseGroups(lTail,8-Length(lTail));
    end
  else
    begin
    lHead:=aText.Split([':']);
    Result:=(Length(lHead)=8) and ParseGroups(lHead,0);
    end;
  if not Result then
    Exit;
  SetLength(aBytes,16);
  for I:=0 to 7 do
    begin
    aBytes[2*I]:=Hi(lWords[I]);
    aBytes[2*I+1]:=Lo(lWords[I]);
    end;
end;


function TLSParseIPAddress(const aText: String): TBytes;

begin
  if not ParseIPv4(aText,Result) and not ParseIPv6(aText,Result) then
    Result:=nil;
end;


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
