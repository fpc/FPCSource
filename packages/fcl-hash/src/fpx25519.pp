{
  This file is part of the Free Component Library.
  Copyright (c) 2026 by the Free Pascal team.

  X25519 Diffie-Hellman function (RFC 7748) with a constant-time Montgomery ladder.

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpx25519;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}
{$R-}{$Q-}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Utils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fphashutils;
{$ENDIF FPC_DOTTEDUNITS}

const
  X25519KeySize = 32;

type
  TX25519Key = array[0..X25519KeySize-1] of Byte;

  { TX25519 }

  TX25519 = record
    // u-coordinate of aScalar times the point with u-coordinate aPoint. Bit 255 of aPoint is ignored.
    class procedure ScalarMult(const aScalar, aPoint: TX25519Key; out aResult: TX25519Key); static;
    // Public key (aPrivate times the base point 9) for the private key aPrivate.
    class procedure PublicKey(const aPrivate: TX25519Key; out aPublic: TX25519Key); static;
    // New key pair from SecureRandomBytes. EHashUtil when no secure random source is available.
    class procedure GenerateKeyPair(out aPrivate, aPublic: TX25519Key); static;
    // Shared secret of aPrivate and aPeerPublic.
    // False with an all-zero aSecret when aPeerPublic is a point of small order.
    class function SharedSecret(const aPrivate, aPeerPublic: TX25519Key; out aSecret: TX25519Key): Boolean; static;
    // Key from aBytes. False with an all-zero aKey when aBytes is not X25519KeySize bytes long.
    class function KeyFromBytes(const aBytes: TBytes; out aKey: TX25519Key): Boolean; static;
    // aKey as an array of X25519KeySize bytes.
    class function KeyToBytes(const aKey: TX25519Key): TBytes; static;
  end;

implementation

type
  // Field element modulo 2^255-19: 16 signed limbs of 16 bits each, least significant first
  TFieldElement = array[0..15] of Int64;

const
  FieldA24: TFieldElement = ($DB41,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0);
  BasePoint: TX25519Key = (9,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);


// Bring every limb of aValue back to 16 bits, folding the excess of the top limb into limb 0
procedure Normalize(var aValue: TFieldElement);

var
  I: Integer;
  lHigh: Int64;

begin
  for I:=0 to 15 do
    begin
    aValue[I]:=aValue[I]+(1 shl 16);
    lHigh:=SarInt64(aValue[I],16);
    if I<15 then
      aValue[I+1]:=aValue[I+1]+lHigh-1
    else
      aValue[0]:=aValue[0]+38*(lHigh-1);
    aValue[I]:=aValue[I]-(lHigh shl 16);
    end;
end;


// Swap aA and aB when aBit is 1, leave them when aBit is 0, without branching on aBit
procedure ConditionalSwap(var aA, aB: TFieldElement; aBit: Int64);

var
  I: Integer;
  lMask, lDiff: Int64;

begin
  lMask:=not (aBit-1);
  for I:=0 to 15 do
    begin
    lDiff:=lMask and (aA[I] xor aB[I]);
    aA[I]:=aA[I] xor lDiff;
    aB[I]:=aB[I] xor lDiff;
    end;
end;


// Canonical little-endian encoding of aValue
procedure Pack(out aResult: TX25519Key; const aValue: TFieldElement);

var
  I, J: Integer;
  lBit: Int64;
  lT, lM: TFieldElement;

begin
  lT:=aValue;
  Normalize(lT);
  Normalize(lT);
  Normalize(lT);
  for J:=0 to 1 do
    begin
    lM[0]:=lT[0]-$FFED;
    for I:=1 to 14 do
      begin
      lM[I]:=lT[I]-$FFFF-(SarInt64(lM[I-1],16) and 1);
      lM[I-1]:=lM[I-1] and $FFFF;
      end;
    lM[15]:=lT[15]-$7FFF-(SarInt64(lM[14],16) and 1);
    lBit:=SarInt64(lM[15],16) and 1;
    lM[14]:=lM[14] and $FFFF;
    ConditionalSwap(lT,lM,1-lBit);
    end;
  for I:=0 to 15 do
    begin
    aResult[2*I]:=Byte(lT[I] and $FF);
    aResult[2*I+1]:=Byte(SarInt64(lT[I],8) and $FF);
    end;
  FillChar(lT,SizeOf(lT),0);
  FillChar(lM,SizeOf(lM),0);
end;


// Field element of the little-endian encoding aKey, with bit 255 cleared
procedure Unpack(out aResult: TFieldElement; const aKey: TX25519Key);

var
  I: Integer;

begin
  for I:=0 to 15 do
    aResult[I]:=aKey[2*I]+(Int64(aKey[2*I+1]) shl 8);
  aResult[15]:=aResult[15] and $7FFF;
end;


// aResult:=aA+aB
procedure FieldAdd(var aResult: TFieldElement; const aA, aB: TFieldElement);

var
  I: Integer;

begin
  for I:=0 to 15 do
    aResult[I]:=aA[I]+aB[I];
end;


// aResult:=aA-aB
procedure FieldSub(var aResult: TFieldElement; const aA, aB: TFieldElement);

var
  I: Integer;

begin
  for I:=0 to 15 do
    aResult[I]:=aA[I]-aB[I];
end;


// aResult:=aA*aB; aResult may be the same variable as aA or aB
procedure FieldMul(var aResult: TFieldElement; const aA, aB: TFieldElement);

var
  I, J: Integer;
  lProduct: array[0..30] of Int64;

begin
  FillChar(lProduct,SizeOf(lProduct),0);
  for I:=0 to 15 do
    for J:=0 to 15 do
      lProduct[I+J]:=lProduct[I+J]+aA[I]*aB[J];
  for I:=0 to 14 do
    lProduct[I]:=lProduct[I]+38*lProduct[I+16];
  for I:=0 to 15 do
    aResult[I]:=lProduct[I];
  Normalize(aResult);
  Normalize(aResult);
end;


// aResult:=aA*aA
procedure FieldSquare(var aResult: TFieldElement; const aA: TFieldElement);

begin
  FieldMul(aResult,aA,aA);
end;


// aResult:=1/aA, computed as aA^(p-2)
procedure FieldInvert(var aResult: TFieldElement; const aA: TFieldElement);

var
  I: Integer;
  lC: TFieldElement;

begin
  lC:=aA;
  for I:=253 downto 0 do
    begin
    FieldSquare(lC,lC);
    if (I<>2) and (I<>4) then
      FieldMul(lC,lC,aA);
    end;
  aResult:=lC;
  FillChar(lC,SizeOf(lC),0);
end;


class procedure TX25519.ScalarMult(const aScalar, aPoint: TX25519Key; out aResult: TX25519Key);

var
  I: Integer;
  lBit: Int64;
  lZ: TX25519Key;
  lX, lA, lB, lC, lD, lE, lF: TFieldElement;

begin
  lZ:=aScalar;
  lZ[31]:=(lZ[31] and 127) or 64;
  lZ[0]:=lZ[0] and 248;
  Unpack(lX,aPoint);
  lB:=lX;
  FillChar(lA,SizeOf(lA),0);
  FillChar(lC,SizeOf(lC),0);
  FillChar(lD,SizeOf(lD),0);
  lA[0]:=1;
  lD[0]:=1;
  for I:=254 downto 0 do
    begin
    lBit:=(lZ[I shr 3] shr (I and 7)) and 1;
    ConditionalSwap(lA,lB,lBit);
    ConditionalSwap(lC,lD,lBit);
    FieldAdd(lE,lA,lC);
    FieldSub(lA,lA,lC);
    FieldAdd(lC,lB,lD);
    FieldSub(lB,lB,lD);
    FieldSquare(lD,lE);
    FieldSquare(lF,lA);
    FieldMul(lA,lC,lA);
    FieldMul(lC,lB,lE);
    FieldAdd(lE,lA,lC);
    FieldSub(lA,lA,lC);
    FieldSquare(lB,lA);
    FieldSub(lC,lD,lF);
    FieldMul(lA,lC,FieldA24);
    FieldAdd(lA,lA,lD);
    FieldMul(lC,lC,lA);
    FieldMul(lA,lD,lF);
    FieldMul(lD,lB,lX);
    FieldSquare(lB,lE);
    ConditionalSwap(lA,lB,lBit);
    ConditionalSwap(lC,lD,lBit);
    end;
  FieldInvert(lC,lC);
  FieldMul(lA,lA,lC);
  Pack(aResult,lA);
  FillChar(lZ,SizeOf(lZ),0);
  FillChar(lX,SizeOf(lX),0);
  FillChar(lA,SizeOf(lA),0);
  FillChar(lB,SizeOf(lB),0);
  FillChar(lC,SizeOf(lC),0);
  FillChar(lD,SizeOf(lD),0);
  FillChar(lE,SizeOf(lE),0);
  FillChar(lF,SizeOf(lF),0);
end;


class procedure TX25519.PublicKey(const aPrivate: TX25519Key; out aPublic: TX25519Key);

begin
  ScalarMult(aPrivate,BasePoint,aPublic);
end;


class procedure TX25519.GenerateKeyPair(out aPrivate, aPublic: TX25519Key);

begin
  SecureRandomBytes(@aPrivate,X25519KeySize);
  PublicKey(aPrivate,aPublic);
end;


class function TX25519.SharedSecret(const aPrivate, aPeerPublic: TX25519Key; out aSecret: TX25519Key): Boolean;

var
  I: Integer;
  lBits: Byte;

begin
  ScalarMult(aPrivate,aPeerPublic,aSecret);
  lBits:=0;
  for I:=0 to X25519KeySize-1 do
    lBits:=lBits or aSecret[I];
  Result:=lBits<>0;
end;


class function TX25519.KeyFromBytes(const aBytes: TBytes; out aKey: TX25519Key): Boolean;

begin
  FillChar(aKey,SizeOf(aKey),0);
  Result:=Length(aBytes)=X25519KeySize;
  if Result then
    Move(aBytes[0],aKey,X25519KeySize);
end;


class function TX25519.KeyToBytes(const aKey: TX25519Key): TBytes;

begin
  Result:=[];
  SetLength(Result,X25519KeySize);
  Move(aKey,Result[0],X25519KeySize);
end;


end.
