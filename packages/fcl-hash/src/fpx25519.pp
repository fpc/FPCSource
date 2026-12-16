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

{$push}{$R-}{$Q-}

type
  // Field element modulo 2^255-19 in radix 2^25.5: limb I has 26 bits when I is even, 25 when odd,
  // and stands for Limb[I]*2^Ceil(25.5*I). Limbs are signed.
  TFieldElement = array[0..9] of Int32;
  // Unreduced 64-bit limbs of a product
  TWideElement = array[0..9] of Int64;

const
  BasePoint: TX25519Key = (9,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);
  // Bits in limb I
  LimbBits: array[0..9] of Byte = (26,25,26,25,26,25,26,25,26,25);
  // Bit offset of limb I in the 255-bit encoding
  LimbOffset: array[0..9] of Byte = (0,26,51,77,102,128,153,179,204,230);
  // Order in which Reduce moves the excess of a limb into the next one
  ReduceOrder: array[0..11] of Byte = (0,4,1,5,2,6,3,7,4,8,9,0);


// Move the excess of limb aIndex of aH, rounded to the nearest multiple, into the next limb; limb 9 folds into limb 0
procedure FoldLimb(var aH: TWideElement; aIndex: Integer); inline;

var
  lBits: Integer;
  lExcess: Int64;

begin
  lBits:=LimbBits[aIndex];
  lExcess:=SarInt64(aH[aIndex]+(Int64(1) shl (lBits-1)),lBits);
  if aIndex=9 then
    aH[0]:=aH[0]+19*lExcess
  else
    aH[aIndex+1]:=aH[aIndex+1]+lExcess;
  aH[aIndex]:=aH[aIndex]-(lExcess shl lBits);
end;


// aH with every limb brought back to its width (plus a sign), as a field element
procedure Reduce(var aH: TWideElement; out aResult: TFieldElement);

var
  I: Integer;

begin
  for I:=0 to High(ReduceOrder) do
    FoldLimb(aH,ReduceOrder[I]);
  for I:=0 to 9 do
    aResult[I]:=Int32(aH[I]);
end;


// Swap aA and aB when aBit is 1, leave them when aBit is 0, without branching on aBit
procedure ConditionalSwap(var aA, aB: TFieldElement; aBit: Int32);

var
  I: Integer;
  lMask, lDiff: Int32;

begin
  lMask:=-aBit;
  for I:=0 to 9 do
    begin
    lDiff:=lMask and (aA[I] xor aB[I]);
    aA[I]:=aA[I] xor lDiff;
    aB[I]:=aB[I] xor lDiff;
    end;
end;


// Canonical little-endian encoding of aValue
procedure Pack(out aResult: TX25519Key; const aValue: TFieldElement);

var
  I, lBits, lOut: Integer;
  lQ, lExcess, lAcc: Int64;
  lH: TWideElement;

begin
  for I:=0 to 9 do
    lH[I]:=aValue[I];
  // lQ is 1 when the value is at least p, 0 otherwise
  lQ:=SarInt64(19*lH[9]+(Int64(1) shl 24),25);
  for I:=0 to 9 do
    lQ:=SarInt64(lH[I]+lQ,LimbBits[I]);
  lH[0]:=lH[0]+19*lQ;
  for I:=0 to 8 do
    begin
    lExcess:=SarInt64(lH[I],LimbBits[I]);
    lH[I+1]:=lH[I+1]+lExcess;
    lH[I]:=lH[I]-(lExcess shl LimbBits[I]);
    end;
  lH[9]:=lH[9] and ((Int64(1) shl 25)-1);
  lAcc:=0;
  lBits:=0;
  lOut:=0;
  for I:=0 to 9 do
    begin
    lAcc:=lAcc or (lH[I] shl lBits);
    lBits:=lBits+LimbBits[I];
    while lBits>=8 do
      begin
      aResult[lOut]:=Byte(lAcc);
      Inc(lOut);
      lAcc:=lAcc shr 8;
      lBits:=lBits-8;
      end;
    end;
  aResult[31]:=Byte(lAcc);
  FillChar(lH,SizeOf(lH),0);
end;


// Field element of the little-endian encoding aKey, with bit 255 cleared
procedure Unpack(out aResult: TFieldElement; const aKey: TX25519Key);

var
  I, J, lFirst, lLast: Integer;
  lValue: QWord;

begin
  for I:=0 to 9 do
    begin
    lFirst:=LimbOffset[I] shr 3;
    lLast:=(LimbOffset[I]+LimbBits[I]-1) shr 3;
    lValue:=0;
    for J:=lLast downto lFirst do
      lValue:=(lValue shl 8) or aKey[J];
    lValue:=lValue shr (LimbOffset[I] and 7);
    aResult[I]:=Int32(lValue and ((QWord(1) shl LimbBits[I])-1));
    end;
end;


// aResult:=aA+aB, without reduction
procedure FieldAdd(out aResult: TFieldElement; const aA, aB: TFieldElement);

var
  I: Integer;

begin
  for I:=0 to 9 do
    aResult[I]:=aA[I]+aB[I];
end;


// aResult:=aA-aB, without reduction
procedure FieldSub(out aResult: TFieldElement; const aA, aB: TFieldElement);

var
  I: Integer;

begin
  for I:=0 to 9 do
    aResult[I]:=aA[I]-aB[I];
end;


// aResult:=aF*aG; aResult may be the same variable as aF or aG
procedure FieldMul(var aResult: TFieldElement; const aF, aG: TFieldElement);

var
  I: Integer;
  lF2, lG19: TFieldElement;
  lH: TWideElement;

begin
  for I:=0 to 9 do
    begin
    lF2[I]:=2*aF[I];
    lG19[I]:=19*aG[I];
    end;
  lH[0]:=Int64(aF[0])*aG[0]+Int64(lF2[1])*lG19[9]+Int64(aF[2])*lG19[8]+Int64(lF2[3])*lG19[7]
         +Int64(aF[4])*lG19[6]+Int64(lF2[5])*lG19[5]+Int64(aF[6])*lG19[4]+Int64(lF2[7])*lG19[3]
         +Int64(aF[8])*lG19[2]+Int64(lF2[9])*lG19[1];
  lH[1]:=Int64(aF[0])*aG[1]+Int64(aF[1])*aG[0]+Int64(aF[2])*lG19[9]+Int64(aF[3])*lG19[8]
         +Int64(aF[4])*lG19[7]+Int64(aF[5])*lG19[6]+Int64(aF[6])*lG19[5]+Int64(aF[7])*lG19[4]
         +Int64(aF[8])*lG19[3]+Int64(aF[9])*lG19[2];
  lH[2]:=Int64(aF[0])*aG[2]+Int64(lF2[1])*aG[1]+Int64(aF[2])*aG[0]+Int64(lF2[3])*lG19[9]
         +Int64(aF[4])*lG19[8]+Int64(lF2[5])*lG19[7]+Int64(aF[6])*lG19[6]+Int64(lF2[7])*lG19[5]
         +Int64(aF[8])*lG19[4]+Int64(lF2[9])*lG19[3];
  lH[3]:=Int64(aF[0])*aG[3]+Int64(aF[1])*aG[2]+Int64(aF[2])*aG[1]+Int64(aF[3])*aG[0]
         +Int64(aF[4])*lG19[9]+Int64(aF[5])*lG19[8]+Int64(aF[6])*lG19[7]+Int64(aF[7])*lG19[6]
         +Int64(aF[8])*lG19[5]+Int64(aF[9])*lG19[4];
  lH[4]:=Int64(aF[0])*aG[4]+Int64(lF2[1])*aG[3]+Int64(aF[2])*aG[2]+Int64(lF2[3])*aG[1]
         +Int64(aF[4])*aG[0]+Int64(lF2[5])*lG19[9]+Int64(aF[6])*lG19[8]+Int64(lF2[7])*lG19[7]
         +Int64(aF[8])*lG19[6]+Int64(lF2[9])*lG19[5];
  lH[5]:=Int64(aF[0])*aG[5]+Int64(aF[1])*aG[4]+Int64(aF[2])*aG[3]+Int64(aF[3])*aG[2]+Int64(aF[4])*aG[1]
         +Int64(aF[5])*aG[0]+Int64(aF[6])*lG19[9]+Int64(aF[7])*lG19[8]+Int64(aF[8])*lG19[7]
         +Int64(aF[9])*lG19[6];
  lH[6]:=Int64(aF[0])*aG[6]+Int64(lF2[1])*aG[5]+Int64(aF[2])*aG[4]+Int64(lF2[3])*aG[3]
         +Int64(aF[4])*aG[2]+Int64(lF2[5])*aG[1]+Int64(aF[6])*aG[0]+Int64(lF2[7])*lG19[9]
         +Int64(aF[8])*lG19[8]+Int64(lF2[9])*lG19[7];
  lH[7]:=Int64(aF[0])*aG[7]+Int64(aF[1])*aG[6]+Int64(aF[2])*aG[5]+Int64(aF[3])*aG[4]+Int64(aF[4])*aG[3]
         +Int64(aF[5])*aG[2]+Int64(aF[6])*aG[1]+Int64(aF[7])*aG[0]+Int64(aF[8])*lG19[9]
         +Int64(aF[9])*lG19[8];
  lH[8]:=Int64(aF[0])*aG[8]+Int64(lF2[1])*aG[7]+Int64(aF[2])*aG[6]+Int64(lF2[3])*aG[5]
         +Int64(aF[4])*aG[4]+Int64(lF2[5])*aG[3]+Int64(aF[6])*aG[2]+Int64(lF2[7])*aG[1]
         +Int64(aF[8])*aG[0]+Int64(lF2[9])*lG19[9];
  lH[9]:=Int64(aF[0])*aG[9]+Int64(aF[1])*aG[8]+Int64(aF[2])*aG[7]+Int64(aF[3])*aG[6]+Int64(aF[4])*aG[5]
         +Int64(aF[5])*aG[4]+Int64(aF[6])*aG[3]+Int64(aF[7])*aG[2]+Int64(aF[8])*aG[1]+Int64(aF[9])*aG[0];
  Reduce(lH,aResult);
end;


// aResult:=aF*aF; aResult may be the same variable as aF
procedure FieldSquare(var aResult: TFieldElement; const aF: TFieldElement);

var
  I: Integer;
  lF2, lF19, lF38: TFieldElement;
  lH: TWideElement;

begin
  for I:=0 to 9 do
    begin
    lF2[I]:=2*aF[I];
    lF19[I]:=19*aF[I];
    lF38[I]:=38*aF[I];
    end;
  lH[0]:=Int64(aF[0])*aF[0]+Int64(lF2[1])*lF38[9]+Int64(lF2[2])*lF19[8]+Int64(lF2[3])*lF38[7]
         +Int64(lF2[4])*lF19[6]+Int64(aF[5])*lF38[5];
  lH[1]:=Int64(lF2[0])*aF[1]+Int64(lF2[2])*lF19[9]+Int64(lF2[3])*lF19[8]+Int64(lF2[4])*lF19[7]
         +Int64(lF2[5])*lF19[6];
  lH[2]:=Int64(lF2[0])*aF[2]+Int64(aF[1])*lF2[1]+Int64(lF2[3])*lF38[9]+Int64(lF2[4])*lF19[8]
         +Int64(lF2[5])*lF38[7]+Int64(aF[6])*lF19[6];
  lH[3]:=Int64(lF2[0])*aF[3]+Int64(lF2[1])*aF[2]+Int64(lF2[4])*lF19[9]+Int64(lF2[5])*lF19[8]
         +Int64(lF2[6])*lF19[7];
  lH[4]:=Int64(lF2[0])*aF[4]+Int64(lF2[1])*lF2[3]+Int64(aF[2])*aF[2]+Int64(lF2[5])*lF38[9]
         +Int64(lF2[6])*lF19[8]+Int64(aF[7])*lF38[7];
  lH[5]:=Int64(lF2[0])*aF[5]+Int64(lF2[1])*aF[4]+Int64(lF2[2])*aF[3]+Int64(lF2[6])*lF19[9]
         +Int64(lF2[7])*lF19[8];
  lH[6]:=Int64(lF2[0])*aF[6]+Int64(lF2[1])*lF2[5]+Int64(lF2[2])*aF[4]+Int64(aF[3])*lF2[3]
         +Int64(lF2[7])*lF38[9]+Int64(aF[8])*lF19[8];
  lH[7]:=Int64(lF2[0])*aF[7]+Int64(lF2[1])*aF[6]+Int64(lF2[2])*aF[5]+Int64(lF2[3])*aF[4]
         +Int64(lF2[8])*lF19[9];
  lH[8]:=Int64(lF2[0])*aF[8]+Int64(lF2[1])*lF2[7]+Int64(lF2[2])*aF[6]+Int64(lF2[3])*lF2[5]
         +Int64(aF[4])*aF[4]+Int64(aF[9])*lF38[9];
  lH[9]:=Int64(lF2[0])*aF[9]+Int64(lF2[1])*aF[8]+Int64(lF2[2])*aF[7]+Int64(lF2[3])*aF[6]
         +Int64(lF2[4])*aF[5];
  Reduce(lH,aResult);
end;


// aResult:=aF squared aCount times
procedure FieldSquareN(var aResult: TFieldElement; const aF: TFieldElement; aCount: Integer);

var
  I: Integer;

begin
  FieldSquare(aResult,aF);
  for I:=2 to aCount do
    FieldSquare(aResult,aResult);
end;


// aResult:=aF*121666, the curve constant (A+2)/4
procedure FieldMulA24(out aResult: TFieldElement; const aF: TFieldElement);

var
  I: Integer;
  lH: TWideElement;

begin
  for I:=0 to 9 do
    lH[I]:=Int64(aF[I])*121666;
  Reduce(lH,aResult);
end;


// aResult:=1/aZ, computed as aZ^(2^255-21) with 254 squarings and 11 multiplications
procedure FieldInvert(out aResult: TFieldElement; const aZ: TFieldElement);

var
  lT0, lT1, lT2, lT3: TFieldElement;

begin
  FieldSquare(lT0,aZ);
  FieldSquareN(lT1,lT0,2);
  FieldMul(lT1,aZ,lT1);
  FieldMul(lT0,lT0,lT1);
  FieldSquare(lT2,lT0);
  FieldMul(lT1,lT1,lT2);
  FieldSquareN(lT2,lT1,5);
  FieldMul(lT1,lT2,lT1);
  FieldSquareN(lT2,lT1,10);
  FieldMul(lT2,lT2,lT1);
  FieldSquareN(lT3,lT2,20);
  FieldMul(lT2,lT3,lT2);
  FieldSquareN(lT2,lT2,10);
  FieldMul(lT1,lT2,lT1);
  FieldSquareN(lT2,lT1,50);
  FieldMul(lT2,lT2,lT1);
  FieldSquareN(lT3,lT2,100);
  FieldMul(lT2,lT3,lT2);
  FieldSquareN(lT2,lT2,50);
  FieldMul(lT1,lT2,lT1);
  FieldSquareN(lT1,lT1,5);
  FieldMul(aResult,lT1,lT0);
  FillChar(lT0,SizeOf(lT0),0);
  FillChar(lT1,SizeOf(lT1),0);
  FillChar(lT2,SizeOf(lT2),0);
  FillChar(lT3,SizeOf(lT3),0);
end;


class procedure TX25519.ScalarMult(const aScalar, aPoint: TX25519Key; out aResult: TX25519Key);

var
  I: Integer;
  lBit, lSwap: Int32;
  lE: TX25519Key;
  lX1, lX2, lZ2, lX3, lZ3, lT0, lT1: TFieldElement;

begin
  lE:=aScalar;
  lE[31]:=(lE[31] and 127) or 64;
  lE[0]:=lE[0] and 248;
  Unpack(lX1,aPoint);
  FillChar(lX2,SizeOf(lX2),0);
  FillChar(lZ2,SizeOf(lZ2),0);
  FillChar(lZ3,SizeOf(lZ3),0);
  lX2[0]:=1;
  lZ3[0]:=1;
  lX3:=lX1;
  lSwap:=0;
  for I:=254 downto 0 do
    begin
    lBit:=(lE[I shr 3] shr (I and 7)) and 1;
    lSwap:=lSwap xor lBit;
    ConditionalSwap(lX2,lX3,lSwap);
    ConditionalSwap(lZ2,lZ3,lSwap);
    lSwap:=lBit;
    FieldSub(lT0,lX3,lZ3);
    FieldSub(lT1,lX2,lZ2);
    FieldAdd(lX2,lX2,lZ2);
    FieldAdd(lZ2,lX3,lZ3);
    FieldMul(lZ3,lT0,lX2);
    FieldMul(lZ2,lZ2,lT1);
    FieldSquare(lT0,lT1);
    FieldSquare(lT1,lX2);
    FieldAdd(lX3,lZ3,lZ2);
    FieldSub(lZ2,lZ3,lZ2);
    FieldMul(lX2,lT1,lT0);
    FieldSub(lT1,lT1,lT0);
    FieldSquare(lZ2,lZ2);
    FieldMulA24(lZ3,lT1);
    FieldSquare(lX3,lX3);
    FieldAdd(lT0,lT0,lZ3);
    FieldMul(lZ3,lX1,lZ2);
    FieldMul(lZ2,lT1,lT0);
    end;
  ConditionalSwap(lX2,lX3,lSwap);
  ConditionalSwap(lZ2,lZ3,lSwap);
  FieldInvert(lZ2,lZ2);
  FieldMul(lX2,lX2,lZ2);
  Pack(aResult,lX2);
  FillChar(lE,SizeOf(lE),0);
  FillChar(lX1,SizeOf(lX1),0);
  FillChar(lX2,SizeOf(lX2),0);
  FillChar(lZ2,SizeOf(lZ2),0);
  FillChar(lX3,SizeOf(lX3),0);
  FillChar(lZ3,SizeOf(lZ3),0);
  FillChar(lT0,SizeOf(lT0),0);
  FillChar(lT1,SizeOf(lT1),0);
end;

{$pop}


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
