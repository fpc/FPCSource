{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 (RFC 8446) ephemeral key exchange: x25519, secp256r1 and secp384r1 key shares.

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
  System.SysUtils, System.Hash.X25519, System.Hash.Ecc, System.Hash.Ecc384, FpTls.Consts, FpTls.Types;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fpx25519, fpecc, fpecc384, FpTls.Consts, FpTls.Types;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Source of random bytes for the x25519 private key.
  TTLSRandomProc = procedure(aBuffer: PByte; aCount: Integer) of object;

  // Ephemeral key pair of one group.
  TTLSKeyExchange = record
  private
    FGroup: TTLSGroup;
    FActive: Boolean;
    FX25519Private: TX25519Key;
    FEccPrivate: TEccPrivateKey;
    FEcc384Private: TEcc384PrivateKey;
    FPublicShare: TBytes;
  public
    // New key pair for aGroup; returns the key share as sent on the wire. aRandom gives the x25519 private key.
    // ETLSError (internal_error) when key generation fails.
    function Generate(aGroup: TTLSGroup; aRandom: TTLSRandomProc): TBytes;
    // Shared secret with the peer key share aPeerShare.
    // ETLSError (illegal_parameter) for a malformed share or an invalid shared value.
    function SharedSecret(const aPeerShare: TBytes): TBytes;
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


{ TTLSKeyExchange }

function TTLSKeyExchange.Generate(aGroup: TTLSGroup; aRandom: TTLSRandomProc): TBytes;

var
  lPublic: TX25519Key;
  lEccPublic: TEccPublicKey;
  lEcc384Public: TEcc384PublicKey;

begin
  Clear;
  Result:=nil;
  FGroup:=aGroup;
  case aGroup of
    tgX25519:
      begin
      aRandom(@FX25519Private[0],X25519KeySize);
      TX25519.PublicKey(FX25519Private,lPublic);
      Result:=TX25519.KeyToBytes(lPublic);
      end;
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
  end;
  FPublicShare:=Result;
  FActive:=True;
end;


function TTLSKeyExchange.SharedSecret(const aPeerShare: TBytes): TBytes;

var
  lPeer, lSecret: TX25519Key;
  lEccPeer: TEccPublicKey;
  lEccSecret: TEccSecretKey;
  lEcc384Peer: TEcc384PublicKey;
  lEcc384Secret: TEcc384SecretKey;
  lOK: Boolean;

begin
  Result:=nil;
  if not FActive then
    raise ETLSError.CreateAlert(TLSAlertInternalError,SErrNoKey);
  lOK:=False;
  case FGroup of
    tgX25519:
      begin
      if not TX25519.KeyFromBytes(aPeerShare,lPeer) then
        raise ETLSError.CreateAlertFmt(TLSAlertIllegalParameter,SErrKeyShareSize,[Length(aPeerShare)]);
      try
        lOK:=TX25519.SharedSecret(FX25519Private,lPeer,lSecret);
        if lOK then
          Result:=TX25519.KeyToBytes(lSecret);
      finally
        FillChar(lSecret,SizeOf(lSecret),0);
      end;
      end;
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
  end;
  if not lOK then
    raise ETLSError.CreateAlert(TLSAlertIllegalParameter,SErrKeyShareValue);
end;


procedure TTLSKeyExchange.Clear;

begin
  FillChar(FX25519Private,SizeOf(FX25519Private),0);
  FillChar(FEccPrivate,SizeOf(FEccPrivate),0);
  FillChar(FEcc384Private,SizeOf(FEcc384Private),0);
  FPublicShare:=nil;
  FActive:=False;
end;


end.
