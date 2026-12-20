{
  This file is part of the Free Component Library.
  Copyright (c) 2023 by the Free Pascal team.

  ECDSA elliptic encryption routines.

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpecdsa;
{$ENDIF FPC_DOTTEDUNITS}

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}
interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Ecc, System.Hash.Ecc384, System.Hash.Sha256;
{$ELSE FPC_DOTTEDUNITS}
uses
  sysutils, fpecc, fpecc384, fpsha256;
{$ENDIF FPC_DOTTEDUNITS}

Type
  { TECDSA }

  TECDSA = record
    // Sign the SHA-256 hash of the UTF-8 encoded aPayLoad; see the TBytes overload
    Class Function SignSHA256(const aPayLoad : String; const aPrivateKey : TECCPrivateKey; out aSignature : TEccSignature) : Boolean; static; overload;
    // Sign the SHA-256 hash of aPayLoad and verify the signature. False with an all-zero aSignature when signing or verifying fails
    Class Function SignSHA256(const aPayLoad : TBytes; const aPrivateKey : TECCPrivateKey; out aSignature : TEccSignature) : Boolean; static; overload;
    Class Function VerifySHA256(const aPayLoad : String; const aPrivateKey : TECCPrivateKey; const aSignature : TEccSignature) : Boolean; static; overload;
    Class Function VerifySHA256(const aPayLoad : TBytes; const aPrivateKey : TECCPrivateKey; const aSignature : TEccSignature) : Boolean; static; overload;
    Class Function VerifySHA256(const aPayLoad : String; const aPublicKey : TECCPublicKey; const aSignature : TEccSignature) : Boolean; static; overload;
    Class Function VerifySHA256(const aPayLoad : TBytes; const aPublicKey : TECCPublicKey; const aSignature : TEccSignature) : Boolean; static;overload;
    // DER encoding (SEQUENCE of INTEGER r and INTEGER s) of the r||s signature aSignature
    Class Function SignatureToDER(const aSignature : TEccSignature) : TBytes; static; overload;
    // r||s signature from its DER encoding. False with an all-zero aSignature when aDER is not valid DER or a value is too large
    Class Function SignatureFromDER(const aDER : TBytes; out aSignature : TEccSignature) : Boolean; static; overload;
    // DER encoding of the P-384 r||s signature aSignature
    Class Function SignatureToDER(const aSignature : TEcc384Signature) : TBytes; static; overload;
    // P-384 r||s signature from its DER encoding. False with an all-zero aSignature when aDER is not valid DER or a value is too large
    Class Function SignatureFromDER(const aDER : TBytes; out aSignature : TEcc384Signature) : Boolean; static; overload;
   end;

implementation

const
  DERSequence = $30;
  DERInteger = $02;


// Writes the DER INTEGER of the unsigned big-endian aSize bytes at aValue into aOut at aPos.
procedure WriteDERInteger(aValue: PByte; aSize: Integer; var aOut: TBytes; var aPos: Integer);

var
  lStart, lLen: Integer;
  lSignByte: Boolean;

begin
  lStart:=0;
  while (lStart<aSize-1) and (aValue[lStart]=0) do
    Inc(lStart);
  lLen:=aSize-lStart;
  lSignByte:=(aValue[lStart] and $80)<>0;
  aOut[aPos]:=DERInteger;
  aOut[aPos+1]:=lLen+Ord(lSignByte);
  Inc(aPos,2);
  if lSignByte then
    begin
    aOut[aPos]:=0;
    Inc(aPos);
    end;
  Move(aValue[lStart],aOut[aPos],lLen);
  Inc(aPos,lLen);
end;


// Reads the DER INTEGER at aPos into the aSize-byte big-endian buffer aValue.
// False for a negative or non-minimal encoding or a value that needs more than aSize bytes.
function ReadDERInteger(const aDER: TBytes; var aPos: Integer; aValue: PByte; aSize: Integer): Boolean;

var
  lLen: Integer;

begin
  Result:=False;
  if (aPos+2>Length(aDER)) or (aDER[aPos]<>DERInteger) then
    Exit;
  lLen:=aDER[aPos+1];
  Inc(aPos,2);
  if (lLen=0) or (lLen>$7F) or (aPos+lLen>Length(aDER)) then
    Exit;
  if (aDER[aPos] and $80)<>0 then
    Exit;
  if (lLen>1) and (aDER[aPos]=0) then
    begin
    if (aDER[aPos+1] and $80)=0 then
      Exit;
    Inc(aPos);
    Dec(lLen);
    end;
  if lLen>aSize then
    Exit;
  FillChar(aValue^,aSize,0);
  Move(aDER[aPos],aValue[aSize-lLen],lLen);
  Inc(aPos,lLen);
  Result:=True;
end;



{ TECDSA }

class Function TECDSA.SignSHA256(const aPayLoad: String; const aPrivateKey: TECCPrivateKey; out aSignature: TEccSignature) : boolean;
begin
  Result:=SignSha256(TEncoding.UTF8.GetAnsiBytes(aPayload),aPrivateKey,aSignature);
end;

class Function TECDSA.SignSHA256(const aPayLoad: TBytes; const aPrivateKey: TECCPrivateKey; out aSignature: TEccSignature) : Boolean;

var
  lSHA256: TSHA256;
  eccHash : TECCHash;
  Pubkey : TECCpublicKey;

begin
  aSignature:=Default(TEccSignature);
  lSHA256.Init;
  lSHA256.Update(aPayload);
  lSHA256.Final;
  Move(lSHA256.Digest[0], eccHash, SizeOf(eccHash));
  Result:=EcdsaSign(aPrivateKey,eccHash,aSignature);
  if Result then
    begin
    EccPublicKeyFromPrivateKey(PubKey,aPrivateKey);
    Result:=EcdsaVerify(Pubkey,eccHash,aSignature);
    end;
  if not Result then
    aSignature:=Default(TEccSignature);
end;

Class Function TECDSA.VerifySHA256(const aPayLoad : String; const aPrivateKey : TECCPrivateKey; const aSignature : TEccSignature) : Boolean; static;

var
  Pubkey : TECCpublicKey;

begin
  EccPublicKeyFromPrivateKey(PubKey,aPrivateKey);
  Result:=VerifySHA256(aPayLoad,PubKey,aSignature);
end;

Class Function TECDSA.VerifySHA256(const aPayLoad : TBytes; const aPrivateKey : TECCPrivateKey; const aSignature : TEccSignature) : Boolean; static;

var
  Pubkey : TECCpublicKey;

begin
  EccPublicKeyFromPrivateKey(PubKey,aPrivateKey);
  Result:=VerifySHA256(aPayLoad,PubKey,aSignature);
end;

Class Function TECDSA.VerifySHA256(const aPayLoad : String; const aPublicKey : TECCPublicKey; const aSignature : TEccSignature) : Boolean; static;

begin
  Result:=VerifySHA256(TEncoding.UTF8.GetAnsiBytes(aPayload),aPublicKey,aSignature);
end;

Class Function TECDSA.VerifySHA256(const aPayLoad : TBytes; const aPublicKey : TECCPublicKey; const aSignature : TEccSignature) : Boolean; static;

var
  lSHA256: TSHA256;
  eccHash : TECCHash;

begin
  lSHA256.Init;
  lSHA256.Update(aPayload);
  lSHA256.Final;
  Move(lSHA256.Digest[0], eccHash, SizeOf(eccHash));
  Result:=EcdsaVerify(aPublickey,eccHash,aSignature);
end;

// DER SEQUENCE of the two aSize-byte big-endian integers at aSignature.
function RSToDER(aSignature: PByte; aSize: Integer): TBytes;

var
  lPos: Integer;

begin
  Result:=nil;
  SetLength(Result,2+2*(3+aSize));
  lPos:=2;
  WriteDERInteger(aSignature,aSize,Result,lPos);
  WriteDERInteger(aSignature+aSize,aSize,Result,lPos);
  Result[0]:=DERSequence;
  Result[1]:=lPos-2;
  SetLength(Result,lPos);
end;


// The two integers of the DER SEQUENCE aDER into aSize-byte big-endian values at aSignature; zeros when False.
function RSFromDER(const aDER: TBytes; aSignature: PByte; aSize: Integer): Boolean;

var
  lPos: Integer;

begin
  FillChar(aSignature^,2*aSize,0);
  Result:=(Length(aDER)>=2) and (aDER[0]=DERSequence) and (aDER[1]<$80) and (aDER[1]=Length(aDER)-2);
  if not Result then
    Exit;
  lPos:=2;
  Result:=ReadDERInteger(aDER,lPos,aSignature,aSize)
          and ReadDERInteger(aDER,lPos,aSignature+aSize,aSize)
          and (lPos=Length(aDER));
  if not Result then
    FillChar(aSignature^,2*aSize,0);
end;


class Function TECDSA.SignatureToDER(const aSignature : TEccSignature) : TBytes;

begin
  Result:=RSToDER(@aSignature[0],ECC_BYTES);
end;


class Function TECDSA.SignatureFromDER(const aDER : TBytes; out aSignature : TEccSignature) : Boolean;

begin
  Result:=RSFromDER(aDER,@aSignature[0],ECC_BYTES);
end;


class Function TECDSA.SignatureToDER(const aSignature : TEcc384Signature) : TBytes;

begin
  Result:=RSToDER(@aSignature[0],ECC384_BYTES);
end;


class Function TECDSA.SignatureFromDER(const aDER : TBytes; out aSignature : TEcc384Signature) : Boolean;

begin
  Result:=RSFromDER(aDER,@aSignature[0],ECC384_BYTES);
end;



end.

