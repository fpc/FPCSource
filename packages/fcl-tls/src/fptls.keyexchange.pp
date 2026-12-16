{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 (RFC 8446) ephemeral key exchange: x25519, secp256r1, secp384r1 and X25519MLKEM768 key shares.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit FpTls.KeyExchange;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.X25519, System.Hash.Ecc, System.Hash.Ecc384, System.Hash.MLKem, FpTls.Consts,
  FpTls.Types;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fpx25519, fpecc, fpecc384, fpmlkem, FpTls.Consts, FpTls.Types;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Client key share of X25519MLKEM768: ML-KEM-768 encapsulation key followed by the x25519 public key.
  TLSHybridClientShareSize = MLKem768EncapsKeySize+X25519KeySize;
  // Server key share of X25519MLKEM768: ML-KEM-768 ciphertext followed by the x25519 public key.
  TLSHybridServerShareSize = MLKem768CiphertextSize+X25519KeySize;

type
  // Source of random bytes for the private keys of x25519 and ML-KEM.
  TTLSRandomProc = procedure(aBuffer: PByte; aCount: Integer) of object;

  // Ephemeral key pair of one group.
  TTLSKeyExchange = record
  private
    FGroup: TTLSGroup;
    FActive: Boolean;
    FX25519Private: TX25519Key;
    FEccPrivate: TEccPrivateKey;
    FEcc384Private: TEcc384PrivateKey;
    FMLKemDecapsKey: TBytes;
    FPublicShare: TBytes;
    function X25519Generate(aRandom: TTLSRandomProc): TBytes;
    function X25519Secret(const aPeerShare: TBytes; aOffset: Integer): TBytes;
    function HybridResponse(const aPeerShare: TBytes; aRandom: TTLSRandomProc; out aSecret: TBytes): TBytes;
  public
    // New key pair for aGroup; returns the key share as sent on the wire. aRandom gives the x25519 private key
    // and the ML-KEM seeds. ETLSError (internal_error) when key generation fails.
    function Generate(aGroup: TTLSGroup; aRandom: TTLSRandomProc): TBytes;
    // Shared secret with the peer key share aPeerShare.
    // ETLSError (illegal_parameter) for a malformed share or an invalid shared value.
    function SharedSecret(const aPeerShare: TBytes): TBytes;
    // Server side: key share answering the client share aPeerShare of aGroup, with the shared secret in aSecret.
    // The private keys are wiped on return. ETLSError (illegal_parameter) for a malformed share, an encapsulation
    // key that fails the modulus check or an invalid shared value.
    function Respond(aGroup: TTLSGroup; const aPeerShare: TBytes; aRandom: TTLSRandomProc;
      out aSecret: TBytes): TBytes;
    // Wipe the private key.
    procedure Clear;
    // Group of the key pair.
    property Group: TTLSGroup read FGroup;
    // True after Generate.
    property Active: Boolean read FActive;
    // Key share returned by Generate.
    property PublicShare: TBytes read FPublicShare;
  end;

// Group with wire code point aCode; False when this implementation does not support it.
function TLSGroupFromCode(aCode: Word; out aGroup: TTLSGroup): Boolean;

implementation

resourcestring
  SErrKeyShareSize = 'Invalid key share of %d bytes';
  SErrKeyShareValue = 'Invalid key share value';
  SErrKeyGeneration = 'Key pair generation failed';
  SErrNoKey = 'No key pair generated';


function TLSGroupFromCode(aCode: Word; out aGroup: TTLSGroup): Boolean;

var
  G: TTLSGroup;

begin
  for G in TTLSGroup do
    if TLSGroupCode(G)=aCode then
      begin
      aGroup:=G;
      Exit(True);
      end;
  aGroup:=Low(TTLSGroup);
  Result:=False;
end;


// aA followed by aB.
function JoinBytes(const aA, aB: TBytes): TBytes;

begin
  Result:=nil;
  SetLength(Result,Length(aA)+Length(aB));
  if Length(aA)>0 then
    Move(aA[0],Result[0],Length(aA));
  if Length(aB)>0 then
    Move(aB[0],Result[Length(aA)],Length(aB));
end;


// Bytes aOffset..aOffset+aCount-1 of aBytes.
function Slice(const aBytes: TBytes; aOffset, aCount: Integer): TBytes;

begin
  Result:=nil;
  SetLength(Result,aCount);
  Move(aBytes[aOffset],Result[0],aCount);
end;


{ TTLSKeyExchange }

function TTLSKeyExchange.X25519Generate(aRandom: TTLSRandomProc): TBytes;

var
  lPublic: TX25519Key;

begin
  aRandom(@FX25519Private[0],X25519KeySize);
  TX25519.PublicKey(FX25519Private,lPublic);
  Result:=TX25519.KeyToBytes(lPublic);
end;


function TTLSKeyExchange.X25519Secret(const aPeerShare: TBytes; aOffset: Integer): TBytes;

var
  lPeer, lSecret: TX25519Key;
  lOK: Boolean;

begin
  Result:=nil;
  if Length(aPeerShare)<>aOffset+X25519KeySize then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aPeerShare)]);
  Move(aPeerShare[aOffset],lPeer,X25519KeySize);
  try
    lOK:=TX25519.SharedSecret(FX25519Private,lPeer,lSecret);
    if lOK then
      Result:=TX25519.KeyToBytes(lSecret);
  finally
    FillChar(lSecret,SizeOf(lSecret),0);
  end;
  if not lOK then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
end;


function TTLSKeyExchange.HybridResponse(const aPeerShare: TBytes; aRandom: TTLSRandomProc;
  out aSecret: TBytes): TBytes;

var
  lEncapsKey, lCiphertext, lMLKem, lX25519: TBytes;
  lM: TMLKemSeed;
  lSecret: TMLKemSharedSecret;

begin
  Result:=nil;
  aSecret:=nil;
  if Length(aPeerShare)<>TLSHybridClientShareSize then
    raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aPeerShare)]);
  lEncapsKey:=Slice(aPeerShare,0,MLKem768EncapsKeySize);
  if not TMLKem768.CheckEncapsKey(lEncapsKey) then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
  lMLKem:=nil;
  lX25519:=nil;
  try
    aRandom(@lM[0],MLKemSeedSize);
    TMLKem768.EncapsulateWithSeed(lEncapsKey,lM,lCiphertext,lSecret);
    SetLength(lMLKem,MLKemSharedSecretSize);
    Move(lSecret[0],lMLKem[0],MLKemSharedSecretSize);
    Result:=JoinBytes(lCiphertext,X25519Generate(aRandom));
    lX25519:=X25519Secret(aPeerShare,MLKem768EncapsKeySize);
    aSecret:=JoinBytes(lMLKem,lX25519);
  finally
    FillChar(lM,SizeOf(lM),0);
    FillChar(lSecret,SizeOf(lSecret),0);
    TLSWipe(lMLKem);
    TLSWipe(lX25519);
  end;
end;


function TTLSKeyExchange.Generate(aGroup: TTLSGroup; aRandom: TTLSRandomProc): TBytes;

var
  lEccPublic: TEccPublicKey;
  lEcc384Public: TEcc384PublicKey;
  lD, lZ: TMLKemSeed;
  lEncapsKey: TBytes;

begin
  Clear;
  Result:=nil;
  FGroup:=aGroup;
  case aGroup of
    tgX25519:
      Result:=X25519Generate(aRandom);
    tgSecp256r1:
      begin
      if not EccMakeKey(lEccPublic,FEccPrivate) then
        raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
      SetLength(Result,1+2*ECC_BYTES);
      if not EccExportX963(lEccPublic,PByteBuffer(PByte(Result)),Length(Result)) then
        raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
      end;
    tgSecp384r1:
      begin
      if not Ecc384MakeKey(lEcc384Public,FEcc384Private) then
        raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
      SetLength(Result,1+2*ECC384_BYTES);
      if not Ecc384ExportX963(lEcc384Public,PByte(Result),Length(Result)) then
        raise ETLSError.CreateAlert(TLSAlertInternalError,SErrKeyGeneration);
      end;
    tgX25519MLKEM768:
      try
        aRandom(@lD[0],MLKemSeedSize);
        aRandom(@lZ[0],MLKemSeedSize);
        TMLKem768.KeyPairFromSeed(lD,lZ,lEncapsKey,FMLKemDecapsKey);
        Result:=JoinBytes(lEncapsKey,X25519Generate(aRandom));
      finally
        FillChar(lD,SizeOf(lD),0);
        FillChar(lZ,SizeOf(lZ),0);
      end;
  end;
  FPublicShare:=Result;
  FActive:=True;
end;


function TTLSKeyExchange.SharedSecret(const aPeerShare: TBytes): TBytes;

var
  lEccPeer: TEccPublicKey;
  lEccSecret: TEccSecretKey;
  lEcc384Peer: TEcc384PublicKey;
  lEcc384Secret: TEcc384SecretKey;
  lMLKemSecret: TMLKemSharedSecret;
  lMLKem, lX25519: TBytes;
  lOK: Boolean;

begin
  Result:=nil;
  if not FActive then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoKey);
  lOK:=True;
  case FGroup of
    tgX25519:
      Result:=X25519Secret(aPeerShare,0);
    tgSecp256r1:
      begin
      if Length(aPeerShare)<>1+2*ECC_BYTES then
        raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aPeerShare)]);
      if not EccImportX963(PByteBuffer(PByte(aPeerShare)),Length(aPeerShare),lEccPeer) then
        raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
      try
        lOK:=EcdhSharedSecret(lEccPeer,FEccPrivate,lEccSecret);
        if lOK then
          begin
          SetLength(Result,SizeOf(lEccSecret));
          Move(lEccSecret[0],Result[0],SizeOf(lEccSecret));
          end;
      finally
        FillChar(lEccSecret,SizeOf(lEccSecret),0);
      end;
      end;
    tgSecp384r1:
      begin
      if Length(aPeerShare)<>1+2*ECC384_BYTES then
        raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aPeerShare)]);
      if not Ecc384ImportX963(PByte(aPeerShare),Length(aPeerShare),lEcc384Peer) then
        raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
      try
        lOK:=Ecdh384SharedSecret(lEcc384Peer,FEcc384Private,lEcc384Secret);
        if lOK then
          begin
          SetLength(Result,SizeOf(lEcc384Secret));
          Move(lEcc384Secret[0],Result[0],SizeOf(lEcc384Secret));
          end;
      finally
        FillChar(lEcc384Secret,SizeOf(lEcc384Secret),0);
      end;
      end;
    tgX25519MLKEM768:
      begin
      if Length(aPeerShare)<>TLSHybridServerShareSize then
        raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aPeerShare)]);
      lMLKem:=nil;
      lX25519:=nil;
      try
        TMLKem768.Decapsulate(FMLKemDecapsKey,Slice(aPeerShare,0,MLKem768CiphertextSize),lMLKemSecret);
        SetLength(lMLKem,MLKemSharedSecretSize);
        Move(lMLKemSecret[0],lMLKem[0],MLKemSharedSecretSize);
        lX25519:=X25519Secret(aPeerShare,MLKem768CiphertextSize);
        Result:=JoinBytes(lMLKem,lX25519);
      finally
        FillChar(lMLKemSecret,SizeOf(lMLKemSecret),0);
        TLSWipe(lMLKem);
        TLSWipe(lX25519);
      end;
      end;
  end;
  if not lOK then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
end;


function TTLSKeyExchange.Respond(aGroup: TTLSGroup; const aPeerShare: TBytes; aRandom: TTLSRandomProc;
  out aSecret: TBytes): TBytes;

begin
  aSecret:=nil;
  try
    if aGroup=tgX25519MLKEM768 then
      begin
      Clear;
      FGroup:=aGroup;
      Result:=HybridResponse(aPeerShare,aRandom,aSecret);
      end
    else
      begin
      Result:=Generate(aGroup,aRandom);
      aSecret:=SharedSecret(aPeerShare);
      end;
  finally
    Clear;
  end;
end;


procedure TTLSKeyExchange.Clear;

begin
  FillChar(FX25519Private,SizeOf(FX25519Private),0);
  FillChar(FEccPrivate,SizeOf(FEccPrivate),0);
  FillChar(FEcc384Private,SizeOf(FEcc384Private),0);
  TLSWipe(FMLKemDecapsKey);
  FPublicShare:=nil;
  FActive:=False;
end;


end.
