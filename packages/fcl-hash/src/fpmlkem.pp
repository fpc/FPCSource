{
  This file is part of the Free Component Library.
  Copyright (c) 2026 by the Free Pascal team.

  ML-KEM-768 key encapsulation mechanism (FIPS 203).

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpmlkem;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}
{$RANGECHECKS OFF}
{$OVERFLOWCHECKS OFF}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

const
  MLKem768EncapsKeySize = 1184;
  MLKem768DecapsKeySize = 2400;
  MLKem768CiphertextSize = 1088;
  MLKemSharedSecretSize = 32;
  MLKemSeedSize = 32;

type
  EMLKem = class(Exception);

  TMLKemSeed = array[0..MLKemSeedSize-1] of Byte;
  TMLKemSharedSecret = array[0..MLKemSharedSecretSize-1] of Byte;

  { TMLKem768 }

  // ML-KEM-768: encapsulation key 1184 bytes, decapsulation key 2400 bytes, ciphertext 1088 bytes.
  TMLKem768 = record
    // Key pair from the seeds aD and aZ (ML-KEM.KeyGen_internal); aD and aZ are secret, uniformly random bytes.
    class procedure KeyPairFromSeed(const aD, aZ: TMLKemSeed; out aEncapsKey, aDecapsKey: TBytes); static;
    // Key pair from operating system random bytes. EMLKem when no random bytes are available.
    class procedure GenerateKeyPair(out aEncapsKey, aDecapsKey: TBytes); static;
    // True when aEncapsKey has the right length and all its coefficients are below q (FIPS 203 section 7.2).
    class function CheckEncapsKey(const aEncapsKey: TBytes): Boolean; static;
    // Ciphertext and shared secret for aEncapsKey with the message aM (ML-KEM.Encaps_internal).
    // EMLKem when CheckEncapsKey fails.
    class procedure EncapsulateWithSeed(const aEncapsKey: TBytes; const aM: TMLKemSeed; out aCiphertext: TBytes;
      out aSecret: TMLKemSharedSecret); static;
    // Ciphertext and shared secret for aEncapsKey with a random message.
    // EMLKem when CheckEncapsKey fails or no random bytes are available.
    class procedure Encapsulate(const aEncapsKey: TBytes; out aCiphertext: TBytes;
      out aSecret: TMLKemSharedSecret); static;
    // Shared secret of aCiphertext; a ciphertext that does not re-encrypt equally gives the implicit rejection
    // secret. EMLKem for a wrong length of key or ciphertext, or a key whose stored hash does not match.
    class procedure Decapsulate(const aDecapsKey, aCiphertext: TBytes; out aSecret: TMLKemSharedSecret); static;
    // Zeroes the bytes of aKey and sets it to nil.
    class procedure WipeKey(var aKey: TBytes); static;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Hash.Utils, System.Hash.Sha3;
{$ELSE FPC_DOTTEDUNITS}
uses
  fphashutils, fpsha3;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrEncapsKeySize = 'Invalid ML-KEM encapsulation key of %d bytes';
  SErrEncapsKeyValue = 'Invalid ML-KEM encapsulation key coefficient';
  SErrDecapsKeySize = 'Invalid ML-KEM decapsulation key of %d bytes';
  SErrDecapsKeyHash = 'Invalid ML-KEM decapsulation key hash';
  SErrCiphertextSize = 'Invalid ML-KEM ciphertext of %d bytes';
  SErrRandom = 'No random bytes available';

const
  N = 256;
  Q = 3329;
  K = 3;
  QInv = -3327;
  BarrettV = 20159;
  ToMontFactor = 1353;
  InvNTTFactor = 1441;
  CompressMul = QWord(330282857);
  PolyBytes = 384;
  DU = 10;
  DV = 4;
  PolyCompressedBytesU = 32*DU;
  PKEDecapsKeySize = K*PolyBytes;
  EncapsHashOffset = PKEDecapsKeySize+MLKem768EncapsKeySize;
  ImplicitRejectOffset = EncapsHashOffset+32;

  Zetas: array[0..127] of Int16 = (
    -1044, -758, -359, -1517, 1493, 1422, 287, 202, -171, 622, 1577, 182, 962, -1202, -1474, 1468,
    573, -1325, 264, 383, -829, 1458, -1602, -130, -681, 1017, 732, 608, -1542, 411, -205, -1571,
    1223, 652, -552, 1015, -1293, 1491, -282, -1544, 516, -8, -320, -666, -1618, -1162, 126, 1469,
    -853, -90, -271, 830, 107, -1421, -247, -951, -398, 961, -1508, -725, 448, -1065, 677, -1275,
    -1103, 430, 555, 843, -1251, 871, 1550, 105, 422, 587, 177, -235, -291, -460, 1574, 1653,
    -246, 778, 1159, -147, -777, 1483, -602, 1119, -1590, 644, -872, 349, 418, 329, -156, -75,
    817, 1097, 603, 610, 1322, -1285, -1465, 384, -1215, -136, 1218, -1335, -874, 220, -1187, -1659,
    -1185, -1530, -1278, 794, -1510, -854, -870, 478, -108, -308, 996, 991, 958, -1460, 1522, 1628);

type
  TPoly = array[0..N-1] of Int16;
  TPolyVec = array[0..K-1] of TPoly;
  TPolyMatrix = array[0..K-1] of TPolyVec;
  TCoeffs = array[0..N-1] of Word;
  THashOut = array[0..63] of Byte;


// a*R^-1 mod q for |a| < q*2^15, result in (-q, q).
function MontgomeryReduce(a: Int32): Int16; inline;

var
  T: Int16;

begin
  T:=Int16(Int16(a)*QInv);
  Result:=Int16(SarLongint(a-Int32(T)*Q,16));
end;


// Centered representative of a mod q.
function BarrettReduce(a: Int16): Int16; inline;

var
  T: Int32;

begin
  T:=SarLongint(BarrettV*Int32(a)+(1 shl 25),26);
  Result:=Int16(a-T*Q);
end;


// Representative of a mod q in [0, q).
function Freeze(a: Int16): Word; inline;

var
  T: Int16;

begin
  T:=BarrettReduce(a);
  Result:=Word(T+(SarSmallint(T,15) and Q));
end;


// a*b*R^-1 mod q.
function FqMul(a, b: Int16): Int16; inline;

begin
  Result:=MontgomeryReduce(Int32(a)*b);
end;


{$IFDEF CPU64}
// round(2^aBits*x/q) mod 2^aBits for x in [0, q).
function CompressValue(x: Word; aBits: Integer): Word; inline;

begin
  Result:=Word((((QWord(x) shl aBits)+1664)*CompressMul) shr 40) and Word((1 shl aBits)-1);
end;
{$ELSE CPU64}
// round(2^aBits*x/q) mod 2^aBits for x in [0, q) and aBits at most 11, with 32-bit multiplications only.
function CompressValue(x: Word; aBits: Integer): Word; inline;

const
  MulHigh = UInt32(CompressMul shr 16);
  MulLow = UInt32(CompressMul and $FFFF);

var
  T, TH, TL, lLow, lMid, lHigh: UInt32;

begin
  T:=(UInt32(x) shl aBits)+UInt32(1664);
  TH:=T shr 16;
  TL:=T and UInt32($FFFF);
  lLow:=TL*MulLow;
  lMid:=TH*MulLow+TL*MulHigh+(lLow shr 16);
  lHigh:=TH*MulHigh;
  T:=(lHigh shr 8)+(((lHigh and UInt32($FF)) shl 16)+lMid) shr 24;
  Result:=Word(T) and Word((1 shl aBits)-1);
end;
{$ENDIF CPU64}


// round(q*y/2^aBits).
function DecompressValue(y: Word; aBits: Integer): Int16; inline;

begin
  Result:=Int16((UInt32(y)*Q+(UInt32(1) shl (aBits-1))) shr aBits);
end;


// Packs the 256 aBits-bit values of aValues, least significant bit first, into 32*aBits bytes at aOut.
procedure PackBits(const aValues: TCoeffs; aBits: Integer; aOut: PByte);

var
  I, lFill: Integer;
  lAcc: UInt32;

begin
  lAcc:=0;
  lFill:=0;
  for I:=0 to N-1 do
    begin
    lAcc:=lAcc or (UInt32(aValues[I]) shl lFill);
    Inc(lFill,aBits);
    while lFill>=8 do
      begin
      aOut^:=Byte(lAcc);
      Inc(aOut);
      lAcc:=lAcc shr 8;
      Dec(lFill,8);
      end;
    end;
end;


// Unpacks 256 aBits-bit values, least significant bit first, from 32*aBits bytes at aIn.
procedure UnpackBits(aIn: PByte; aBits: Integer; out aValues: TCoeffs);

var
  I, lFill: Integer;
  lAcc, lMask: UInt32;

begin
  lAcc:=0;
  lFill:=0;
  lMask:=(UInt32(1) shl aBits)-1;
  for I:=0 to N-1 do
    begin
    while lFill<aBits do
      begin
      lAcc:=lAcc or (UInt32(aIn^) shl lFill);
      Inc(aIn);
      Inc(lFill,8);
      end;
    aValues[I]:=Word(lAcc and lMask);
    lAcc:=lAcc shr aBits;
    Dec(lFill,aBits);
    end;
end;


// Barrett-reduces every coefficient of aPoly.
procedure PolyReduce(var aPoly: TPoly);

var
  I: Integer;

begin
  for I:=0 to N-1 do
    aPoly[I]:=BarrettReduce(aPoly[I]);
end;


// aPoly:=aPoly+aOther, without reduction.
procedure PolyAdd(var aPoly: TPoly; const aOther: TPoly);

var
  I: Integer;

begin
  for I:=0 to N-1 do
    aPoly[I]:=aPoly[I]+aOther[I];
end;


// aPoly:=aA-aB, without reduction.
procedure PolySub(out aPoly: TPoly; const aA, aB: TPoly);

var
  I: Integer;

begin
  for I:=0 to N-1 do
    aPoly[I]:=aA[I]-aB[I];
end;


// Multiplies every coefficient of aPoly by R mod q.
procedure PolyToMont(var aPoly: TPoly);

var
  I: Integer;

begin
  for I:=0 to N-1 do
    aPoly[I]:=FqMul(aPoly[I],ToMontFactor);
end;


// Forward NTT of aPoly (coefficients below 4096 in absolute value), result Barrett-reduced.
procedure PolyNTT(var aPoly: TPoly);

var
  lLen, lStart, J, lK: Integer;
  T, lZeta: Int16;

begin
  lK:=1;
  lLen:=128;
  while lLen>=2 do
    begin
    lStart:=0;
    while lStart<N do
      begin
      lZeta:=Zetas[lK];
      Inc(lK);
      for J:=lStart to lStart+lLen-1 do
        begin
        T:=FqMul(lZeta,aPoly[J+lLen]);
        aPoly[J+lLen]:=aPoly[J]-T;
        aPoly[J]:=aPoly[J]+T;
        end;
      Inc(lStart,2*lLen);
      end;
    lLen:=lLen shr 1;
    end;
  PolyReduce(aPoly);
end;


// Inverse NTT of aPoly, multiplied by R mod q.
procedure PolyInvNTT(var aPoly: TPoly);

var
  lLen, lStart, J, lK: Integer;
  T, lZeta: Int16;

begin
  lK:=127;
  lLen:=2;
  while lLen<=128 do
    begin
    lStart:=0;
    while lStart<N do
      begin
      lZeta:=Zetas[lK];
      Dec(lK);
      for J:=lStart to lStart+lLen-1 do
        begin
        T:=aPoly[J];
        aPoly[J]:=BarrettReduce(T+aPoly[J+lLen]);
        aPoly[J+lLen]:=FqMul(lZeta,aPoly[J+lLen]-T);
        end;
      Inc(lStart,2*lLen);
      end;
    lLen:=lLen shl 1;
    end;
  for J:=0 to N-1 do
    aPoly[J]:=FqMul(aPoly[J],InvNTTFactor);
end;


// aPoly:=aA*aB*R^-1 in the NTT domain (degree-1 products modulo X^2-zeta).
procedure PolyBaseMul(out aPoly: TPoly; const aA, aB: TPoly);

var
  I, J: Integer;
  lZeta: Int16;

begin
  for I:=0 to (N div 4)-1 do
    begin
    lZeta:=Zetas[64+I];
    J:=4*I;
    aPoly[J]:=FqMul(FqMul(aA[J+1],aB[J+1]),lZeta)+FqMul(aA[J],aB[J]);
    aPoly[J+1]:=FqMul(aA[J],aB[J+1])+FqMul(aA[J+1],aB[J]);
    aPoly[J+2]:=FqMul(FqMul(aA[J+3],aB[J+3]),-lZeta)+FqMul(aA[J+2],aB[J+2]);
    aPoly[J+3]:=FqMul(aA[J+2],aB[J+3])+FqMul(aA[J+3],aB[J+2]);
    end;
end;


// aPoly:=sum of aA[i]*aB[i]*R^-1, Barrett-reduced.
procedure VecBaseMulAcc(out aPoly: TPoly; const aA, aB: TPolyVec);

var
  I: Integer;
  T: TPoly;

begin
  PolyBaseMul(aPoly,aA[0],aB[0]);
  for I:=1 to K-1 do
    begin
    PolyBaseMul(T,aA[I],aB[I]);
    PolyAdd(aPoly,T);
    end;
  PolyReduce(aPoly);
end;


// ByteEncode12 of aPoly reduced to [0, q) into 384 bytes at aOut.
procedure PolyToBytes(const aPoly: TPoly; aOut: PByte);

var
  I: Integer;
  lValues: TCoeffs;

begin
  for I:=0 to N-1 do
    lValues[I]:=Freeze(aPoly[I]);
  PackBits(lValues,12,aOut);
  FillChar(lValues,SizeOf(lValues),0);
end;


// ByteDecode12 of the 384 bytes at aIn, coefficients reduced modulo q.
procedure PolyFromBytes(out aPoly: TPoly; aIn: PByte);

var
  I: Integer;
  lValues: TCoeffs;
  T: Int16;

begin
  UnpackBits(aIn,12,lValues);
  for I:=0 to N-1 do
    begin
    T:=Int16(lValues[I])-Q;
    aPoly[I]:=T+(SarSmallint(T,15) and Q);
    end;
  FillChar(lValues,SizeOf(lValues),0);
end;


// True when all 256 12-bit values in the 384 bytes at aIn are below q.
function PolyBytesValid(aIn: PByte): Boolean;

var
  I: Integer;
  lValues: TCoeffs;

begin
  UnpackBits(aIn,12,lValues);
  Result:=True;
  for I:=0 to N-1 do
    if lValues[I]>=Q then
      Result:=False;
end;


// Compress and ByteEncode with aBits bits of aPoly into 32*aBits bytes at aOut.
procedure PolyCompress(const aPoly: TPoly; aBits: Integer; aOut: PByte);

var
  I: Integer;
  lValues: TCoeffs;

begin
  for I:=0 to N-1 do
    lValues[I]:=CompressValue(Freeze(aPoly[I]),aBits);
  PackBits(lValues,aBits,aOut);
  FillChar(lValues,SizeOf(lValues),0);
end;


// ByteDecode and Decompress with aBits bits from 32*aBits bytes at aIn.
procedure PolyDecompress(out aPoly: TPoly; aBits: Integer; aIn: PByte);

var
  I: Integer;
  lValues: TCoeffs;

begin
  UnpackBits(aIn,aBits,lValues);
  for I:=0 to N-1 do
    aPoly[I]:=DecompressValue(lValues[I],aBits);
end;


// Decompress1 of the 256 message bits at aMsg.
procedure PolyFromMsg(out aPoly: TPoly; aMsg: PByte);

var
  I, J: Integer;

begin
  for I:=0 to 31 do
    for J:=0 to 7 do
      aPoly[8*I+J]:=Int16(-Int16((aMsg[I] shr J) and 1) and ((Q+1) div 2));
end;


// SampleNTT: uniform polynomial from SHAKE128(aRho || aFirst || aSecond).
procedure SampleNTT(out aPoly: TPoly; aRho: PByte; aFirst, aSecond: Byte);

var
  lShake: TShake;
  lBuf: array[0..Shake128Rate-1] of Byte;
  lIndex: array[0..1] of Byte;
  lCount, lPos: Integer;
  D1, D2: Word;

begin
  lShake.Init(shake128);
  lShake.Absorb(aRho,32);
  lIndex[0]:=aFirst;
  lIndex[1]:=aSecond;
  lShake.Absorb(@lIndex[0],2);
  lCount:=0;
  while lCount<N do
    begin
    lShake.Squeeze(@lBuf[0],Shake128Rate);
    lPos:=0;
    while (lPos<Shake128Rate) and (lCount<N) do
      begin
      D1:=lBuf[lPos] or (Word(lBuf[lPos+1] and $0F) shl 8);
      D2:=(lBuf[lPos+1] shr 4) or (Word(lBuf[lPos+2]) shl 4);
      Inc(lPos,3);
      if D1<Q then
        begin
        aPoly[lCount]:=Int16(D1);
        Inc(lCount);
        end;
      if (D2<Q) and (lCount<N) then
        begin
        aPoly[lCount]:=Int16(D2);
        Inc(lCount);
        end;
      end;
    end;
  lShake.Clear;
end;


// Matrix A (aTransposed False) or its transpose from the seed aRho.
procedure GenMatrix(out aMatrix: TPolyMatrix; aRho: PByte; aTransposed: Boolean);

var
  I, J: Integer;

begin
  for I:=0 to K-1 do
    for J:=0 to K-1 do
      if aTransposed then
        SampleNTT(aMatrix[I][J],aRho,I,J)
      else
        SampleNTT(aMatrix[I][J],aRho,J,I);
end;


// SamplePolyCBD with eta 2 from PRF(aSeed, aNonce) = SHAKE256(aSeed || aNonce, 128 bytes).
procedure SampleCBD2(out aPoly: TPoly; aSeed: PByte; aNonce: Byte);

var
  lShake: TShake;
  lBuf: array[0..127] of Byte;
  I, J: Integer;
  T, D: UInt32;

begin
  lShake.Init(shake256);
  lShake.Absorb(aSeed,32);
  lShake.Absorb(@aNonce,1);
  lShake.Squeeze(@lBuf[0],SizeOf(lBuf));
  lShake.Clear;
  for I:=0 to 31 do
    begin
    T:=lBuf[4*I] or (UInt32(lBuf[4*I+1]) shl 8) or (UInt32(lBuf[4*I+2]) shl 16) or (UInt32(lBuf[4*I+3]) shl 24);
    D:=(T and $55555555)+((T shr 1) and $55555555);
    for J:=0 to 7 do
      aPoly[8*I+J]:=Int16((D shr (4*J)) and 3)-Int16((D shr (4*J+2)) and 3);
    end;
  FillChar(lBuf,SizeOf(lBuf),0);
end;


// G: SHA3-512 of aLen1 bytes at aData1 followed by aLen2 bytes at aData2.
procedure HashG(aData1: PByte; aLen1: Integer; aData2: PByte; aLen2: Integer; out aOut: THashOut);

var
  lHash: TSHA3;

begin
  lHash.Init(sha3_512);
  lHash.Update(aData1,aLen1);
  lHash.Update(aData2,aLen2);
  lHash.Final(@aOut[0]);
end;


// H: SHA3-256 of aLen bytes at aData into 32 bytes at aOut.
procedure HashH(aData: PByte; aLen: Integer; aOut: PByte);

var
  lHash: TSHA3;

begin
  lHash.Init(sha3_256);
  lHash.Update(aData,aLen);
  lHash.Final(aOut);
end;


// K-PKE.KeyGen from aD: encapsulation key (1184 bytes) at aEK, decryption key (1152 bytes) at aDK.
procedure PKEKeyGen(aD: PByte; aEK, aDK: PByte);

var
  lG: THashOut;
  lK: Byte;
  lA: TPolyMatrix;
  lS, lE, lT: TPolyVec;
  I: Integer;

begin
  lK:=K;
  HashG(aD,32,@lK,1,lG);
  GenMatrix(lA,@lG[0],False);
  for I:=0 to K-1 do
    SampleCBD2(lS[I],@lG[32],I);
  for I:=0 to K-1 do
    SampleCBD2(lE[I],@lG[32],K+I);
  for I:=0 to K-1 do
    begin
    PolyNTT(lS[I]);
    PolyNTT(lE[I]);
    end;
  for I:=0 to K-1 do
    begin
    VecBaseMulAcc(lT[I],lA[I],lS);
    PolyToMont(lT[I]);
    PolyAdd(lT[I],lE[I]);
    PolyReduce(lT[I]);
    PolyToBytes(lT[I],aEK+PolyBytes*I);
    PolyToBytes(lS[I],aDK+PolyBytes*I);
    end;
  Move(lG[0],(aEK+PolyBytes*K)^,32);
  FillChar(lG,SizeOf(lG),0);
  FillChar(lS,SizeOf(lS),0);
  FillChar(lE,SizeOf(lE),0);
end;


// K-PKE.Encrypt of the 32-byte message aM with the encapsulation key aEK and the seed aR into 1088 bytes at aCT.
procedure PKEEncrypt(aEK, aM, aR, aCT: PByte);

var
  lAt: TPolyMatrix;
  lT, lY, lE1, lU: TPolyVec;
  lE2, lV, lMsg: TPoly;
  I: Integer;

begin
  for I:=0 to K-1 do
    PolyFromBytes(lT[I],aEK+PolyBytes*I);
  GenMatrix(lAt,aEK+PolyBytes*K,True);
  for I:=0 to K-1 do
    SampleCBD2(lY[I],aR,I);
  for I:=0 to K-1 do
    SampleCBD2(lE1[I],aR,K+I);
  SampleCBD2(lE2,aR,2*K);
  for I:=0 to K-1 do
    PolyNTT(lY[I]);
  for I:=0 to K-1 do
    VecBaseMulAcc(lU[I],lAt[I],lY);
  VecBaseMulAcc(lV,lT,lY);
  for I:=0 to K-1 do
    begin
    PolyInvNTT(lU[I]);
    PolyAdd(lU[I],lE1[I]);
    PolyReduce(lU[I]);
    PolyCompress(lU[I],DU,aCT+PolyCompressedBytesU*I);
    end;
  PolyInvNTT(lV);
  PolyAdd(lV,lE2);
  PolyFromMsg(lMsg,aM);
  PolyAdd(lV,lMsg);
  PolyReduce(lV);
  PolyCompress(lV,DV,aCT+PolyCompressedBytesU*K);
  FillChar(lY,SizeOf(lY),0);
  FillChar(lE1,SizeOf(lE1),0);
  FillChar(lE2,SizeOf(lE2),0);
  FillChar(lU,SizeOf(lU),0);
  FillChar(lV,SizeOf(lV),0);
  FillChar(lMsg,SizeOf(lMsg),0);
end;


// K-PKE.Decrypt of the ciphertext aCT with the decryption key aDK into the 32-byte message aM.
procedure PKEDecrypt(aDK, aCT, aM: PByte);

var
  lU, lS: TPolyVec;
  lV, lW, lDiff: TPoly;
  lValues: TCoeffs;
  I: Integer;

begin
  for I:=0 to K-1 do
    begin
    PolyDecompress(lU[I],DU,aCT+PolyCompressedBytesU*I);
    PolyNTT(lU[I]);
    PolyFromBytes(lS[I],aDK+PolyBytes*I);
    end;
  PolyDecompress(lV,DV,aCT+PolyCompressedBytesU*K);
  VecBaseMulAcc(lW,lS,lU);
  PolyInvNTT(lW);
  PolySub(lDiff,lV,lW);
  for I:=0 to N-1 do
    lValues[I]:=CompressValue(Freeze(lDiff[I]),1);
  PackBits(lValues,1,aM);
  FillChar(lS,SizeOf(lS),0);
  FillChar(lW,SizeOf(lW),0);
  FillChar(lDiff,SizeOf(lDiff),0);
  FillChar(lValues,SizeOf(lValues),0);
end;


// EMLKem unless aEncapsKey passes CheckEncapsKey.
procedure ValidateEncapsKey(const aEncapsKey: TBytes);

var
  I: Integer;

begin
  if Length(aEncapsKey)<>MLKem768EncapsKeySize then
    raise EMLKem.CreateFmt(SErrEncapsKeySize,[Length(aEncapsKey)]);
  for I:=0 to K-1 do
    if not PolyBytesValid(@aEncapsKey[PolyBytes*I]) then
      raise EMLKem.Create(SErrEncapsKeyValue);
end;


// aCount random bytes at aBuffer. EMLKem when none are available.
procedure RandomBytes(aBuffer: PByte; aCount: Integer);

begin
  if not CryptoGetRandomBytes(aBuffer,aCount) then
    raise EMLKem.Create(SErrRandom);
end;


{ TMLKem768 }

class procedure TMLKem768.KeyPairFromSeed(const aD, aZ: TMLKemSeed; out aEncapsKey, aDecapsKey: TBytes);

begin
  aEncapsKey:=nil;
  aDecapsKey:=nil;
  SetLength(aEncapsKey,MLKem768EncapsKeySize);
  SetLength(aDecapsKey,MLKem768DecapsKeySize);
  PKEKeyGen(@aD[0],@aEncapsKey[0],@aDecapsKey[0]);
  Move(aEncapsKey[0],aDecapsKey[PKEDecapsKeySize],MLKem768EncapsKeySize);
  HashH(@aEncapsKey[0],MLKem768EncapsKeySize,@aDecapsKey[EncapsHashOffset]);
  Move(aZ[0],aDecapsKey[ImplicitRejectOffset],MLKemSeedSize);
end;


class procedure TMLKem768.GenerateKeyPair(out aEncapsKey, aDecapsKey: TBytes);

var
  lD, lZ: TMLKemSeed;

begin
  try
    RandomBytes(@lD[0],SizeOf(lD));
    RandomBytes(@lZ[0],SizeOf(lZ));
    KeyPairFromSeed(lD,lZ,aEncapsKey,aDecapsKey);
  finally
    FillChar(lD,SizeOf(lD),0);
    FillChar(lZ,SizeOf(lZ),0);
  end;
end;


class function TMLKem768.CheckEncapsKey(const aEncapsKey: TBytes): Boolean;

var
  I: Integer;

begin
  Result:=Length(aEncapsKey)=MLKem768EncapsKeySize;
  if Result then
    for I:=0 to K-1 do
      if not PolyBytesValid(@aEncapsKey[PolyBytes*I]) then
        Result:=False;
end;


class procedure TMLKem768.EncapsulateWithSeed(const aEncapsKey: TBytes; const aM: TMLKemSeed;
  out aCiphertext: TBytes; out aSecret: TMLKemSharedSecret);

var
  lH: array[0..31] of Byte;
  lG: THashOut;

begin
  ValidateEncapsKey(aEncapsKey);
  HashH(@aEncapsKey[0],MLKem768EncapsKeySize,@lH[0]);
  HashG(@aM[0],MLKemSeedSize,@lH[0],SizeOf(lH),lG);
  aCiphertext:=nil;
  SetLength(aCiphertext,MLKem768CiphertextSize);
  PKEEncrypt(@aEncapsKey[0],@aM[0],@lG[32],@aCiphertext[0]);
  Move(lG[0],aSecret[0],MLKemSharedSecretSize);
  FillChar(lG,SizeOf(lG),0);
end;


class procedure TMLKem768.Encapsulate(const aEncapsKey: TBytes; out aCiphertext: TBytes;
  out aSecret: TMLKemSharedSecret);

var
  lM: TMLKemSeed;

begin
  try
    RandomBytes(@lM[0],SizeOf(lM));
    EncapsulateWithSeed(aEncapsKey,lM,aCiphertext,aSecret);
  finally
    FillChar(lM,SizeOf(lM),0);
  end;
end;


class procedure TMLKem768.Decapsulate(const aDecapsKey, aCiphertext: TBytes; out aSecret: TMLKemSharedSecret);

var
  lH: array[0..31] of Byte;
  lM: TMLKemSeed;
  lG: THashOut;
  lReject: TMLKemSharedSecret;
  lCT: array[0..MLKem768CiphertextSize-1] of Byte;
  lShake: TShake;
  lDiff, lMask: Byte;
  I: Integer;

begin
  if Length(aDecapsKey)<>MLKem768DecapsKeySize then
    raise EMLKem.CreateFmt(SErrDecapsKeySize,[Length(aDecapsKey)]);
  if Length(aCiphertext)<>MLKem768CiphertextSize then
    raise EMLKem.CreateFmt(SErrCiphertextSize,[Length(aCiphertext)]);
  HashH(@aDecapsKey[PKEDecapsKeySize],MLKem768EncapsKeySize,@lH[0]);
  if not CompareMem(@lH[0],@aDecapsKey[EncapsHashOffset],SizeOf(lH)) then
    raise EMLKem.Create(SErrDecapsKeyHash);
  PKEDecrypt(@aDecapsKey[0],@aCiphertext[0],@lM[0]);
  HashG(@lM[0],MLKemSeedSize,@aDecapsKey[EncapsHashOffset],32,lG);
  lShake.Init(shake256);
  lShake.Absorb(@aDecapsKey[ImplicitRejectOffset],MLKemSeedSize);
  lShake.Absorb(@aCiphertext[0],MLKem768CiphertextSize);
  lShake.Squeeze(@lReject[0],MLKemSharedSecretSize);
  lShake.Clear;
  PKEEncrypt(@aDecapsKey[PKEDecapsKeySize],@lM[0],@lG[32],@lCT[0]);
  lDiff:=0;
  for I:=0 to MLKem768CiphertextSize-1 do
    lDiff:=lDiff or (lCT[I] xor aCiphertext[I]);
  // $FF when the ciphertexts differ, 0 when they are equal.
  lMask:=Byte(-Int32((UInt32(lDiff)+$FF) shr 8));
  for I:=0 to MLKemSharedSecretSize-1 do
    aSecret[I]:=lG[I] xor (lMask and (lG[I] xor lReject[I]));
  FillChar(lM,SizeOf(lM),0);
  FillChar(lG,SizeOf(lG),0);
  FillChar(lReject,SizeOf(lReject),0);
  FillChar(lCT,SizeOf(lCT),0);
  lDiff:=0;
  lMask:=0;
end;


class procedure TMLKem768.WipeKey(var aKey: TBytes);

begin
  if Length(aKey)>0 then
    FillChar(aKey[0],Length(aKey),0);
  aKey:=nil;
end;


end.
