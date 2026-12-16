{
  This file is part of the Free Component Library.
  Copyright (c) 2026 by the Free Pascal team.

  AES-GCM authenticated encryption (NIST SP 800-38D) with a constant-time GHASH.

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpaesgcm;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Hash.Aes;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, fpaes;
{$ENDIF FPC_DOTTEDUNITS}

const
  AESGCMTagSize = 16;
  // Largest plaintext of one message: 2^32-2 counter blocks (NIST SP 800-38D section 5.2.1.1).
  AESGCMMaxData = Int64(68719476704);
  // Largest nonce and additional data: 2^64-1 bits.
  AESGCMMaxAD = Int64(2305843009213693951);

type
  EAESGCM = class(Exception);

  { TAESGCM }

  TAESGCM = record
  private
    FAES: TAES;
    FHashKeyHi, FHashKeyLo: QWord;
    FCLMul: Boolean;
    FHashPowers: array[0..63] of Byte;
    procedure InitHashPowers;
    procedure HashMul(var aHi, aLo: QWord);
    procedure HashUpdate(var aHi, aLo: QWord; aData: PByte; aLen: SizeInt);
    procedure HashLengths(var aHi, aLo: QWord; aLen1, aLen2: SizeInt);
    procedure CounterBlock0(aNonce: PByte; aNonceLen: SizeInt; out aJ0: TAESBlock);
    procedure CounterCrypt(const aJ0: TAESBlock; aIn, aOut: PByte; aLen: SizeInt);
    procedure ComputeTag(const aJ0: TAESBlock; aAD: PByte; aADLen: SizeInt; aCipher: PByte; aCipherLen: SizeInt;
      out aTag: TAESBlock);
    procedure CheckLengths(aNonceLen, aADLen, aDataLen: SizeInt; aMaxDataLen: Int64);
  public
    // Set the AES key of aKeyLen bytes at aKey (16, 24 or 32). EAES for another length.
    procedure Init(aKey: PByte; aKeyLen: SizeInt); overload;
    // Set the AES key aKey (16, 24 or 32 bytes). EAES for another length.
    procedure Init(const aKey: TBytes); overload;
    // Encrypt aDataLen bytes of aData into aOut, followed by the AESGCMTagSize-byte tag.
    // aOut has room for aDataLen+AESGCMTagSize bytes and may be aData. aNonceLen is at least 1; 12 is the usual size.
    // aDataLen is at most AESGCMMaxData, aNonceLen and aADLen at most AESGCMMaxAD.
    procedure Seal(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte; aDataLen: SizeInt;
      aOut: PByte); overload;
    // Decrypt aDataLen bytes (ciphertext followed by the tag) into aOut, which has room for aDataLen-AESGCMTagSize bytes
    // and may be aData. False, with aOut zeroed, when aDataLen is below AESGCMTagSize or the tag does not match.
    function Open(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte; aDataLen: SizeInt;
      aOut: PByte): Boolean; overload;
    // Ciphertext of aData followed by the tag.
    function Seal(const aNonce, aAD, aData: TBytes): TBytes; overload;
    // Plaintext of aData (ciphertext followed by the tag) in aPlain. False with an empty aPlain when authentication fails.
    function Open(const aNonce, aAD, aData: TBytes; out aPlain: TBytes): Boolean; overload;
    // Wipe the key.
    procedure Clear;
  end;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Hash.Utils;
{$ELSE FPC_DOTTEDUNITS}
uses
  fphashutils;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrNonceLength = 'Invalid AES-GCM nonce length: %d';
  SErrDataLength = 'Invalid AES-GCM data length: %d';

{$IF defined(CPUX86_64) and not defined(AESPASCAL)}
  {$DEFINE GHASHCLMUL}
{$ENDIF}

type
  // GHASH value as the 128-bit integer Hi:Lo, Hi holding the first 8 bytes of the block big-endian
  TGHashValue = record
    Lo, Hi: QWord;
  end;

{$IFDEF GHASHCLMUL}
{$i ghashx86_64.inc}
{$ENDIF}


// Big-endian 64-bit value at aData
function LoadBE64(aData: PByte): QWord;

var
  I: Integer;

begin
  Result:=0;
  for I:=0 to 7 do
    Result:=(Result shl 8) or aData[I];
end;


// Store aValue big-endian at aData
procedure StoreBE64(aValue: QWord; aData: PByte);

var
  I: Integer;

begin
  for I:=7 downto 0 do
    begin
    aData[I]:=Byte(aValue);
    aValue:=aValue shr 8;
    end;
end;


{$IFDEF CPU64}
{$push}{$R-}{$Q-}
// Lower 64 bits of the product of aX and aY as polynomials over GF(2), using integer multiplications with 3-bit gaps
function ClMulLow(aX, aY: QWord): QWord;

const
  M0 = QWord($1111111111111111);
  M1 = QWord($2222222222222222);
  M2 = QWord($4444444444444444);
  M3 = QWord($8888888888888888);

var
  lX0, lX1, lX2, lX3, lY0, lY1, lY2, lY3: QWord;

begin
  lX0:=aX and M0;
  lX1:=aX and M1;
  lX2:=aX and M2;
  lX3:=aX and M3;
  lY0:=aY and M0;
  lY1:=aY and M1;
  lY2:=aY and M2;
  lY3:=aY and M3;
  Result:=(((lX0*lY0) xor (lX1*lY3) xor (lX2*lY2) xor (lX3*lY1)) and M0)
    or (((lX0*lY1) xor (lX1*lY0) xor (lX2*lY3) xor (lX3*lY2)) and M1)
    or (((lX0*lY2) xor (lX1*lY1) xor (lX2*lY0) xor (lX3*lY3)) and M2)
    or (((lX0*lY3) xor (lX1*lY2) xor (lX2*lY1) xor (lX3*lY0)) and M3);
end;
{$pop}


// aX with the order of its 64 bits reversed
function Reverse64(aX: QWord): QWord;

begin
  aX:=((aX and QWord($5555555555555555)) shl 1) or ((aX shr 1) and QWord($5555555555555555));
  aX:=((aX and QWord($3333333333333333)) shl 2) or ((aX shr 2) and QWord($3333333333333333));
  aX:=((aX and QWord($0F0F0F0F0F0F0F0F)) shl 4) or ((aX shr 4) and QWord($0F0F0F0F0F0F0F0F));
  aX:=((aX and QWord($00FF00FF00FF00FF)) shl 8) or ((aX shr 8) and QWord($00FF00FF00FF00FF));
  aX:=((aX and QWord($0000FFFF0000FFFF)) shl 16) or ((aX shr 16) and QWord($0000FFFF0000FFFF));
  Result:=(aX shl 32) or (aX shr 32);
end;


procedure TAESGCM.HashMul(var aHi, aLo: QWord);

var
  lH0, lH1, lH2, lH0R, lH1R, lH2R: QWord;
  lY0, lY1, lY2, lY0R, lY1R, lY2R: QWord;
  lZ0, lZ1, lZ2, lZ0H, lZ1H, lZ2H: QWord;
  lV0, lV1, lV2, lV3: QWord;

begin
  lH1:=FHashKeyHi;
  lH0:=FHashKeyLo;
  lH2:=lH0 xor lH1;
  lH0R:=Reverse64(lH0);
  lH1R:=Reverse64(lH1);
  lH2R:=lH0R xor lH1R;
  lY1:=aHi;
  lY0:=aLo;
  lY2:=lY0 xor lY1;
  lY0R:=Reverse64(lY0);
  lY1R:=Reverse64(lY1);
  lY2R:=lY0R xor lY1R;
  // Karatsuba: low halves directly, high halves through bit reversal
  lZ0:=ClMulLow(lY0,lH0);
  lZ1:=ClMulLow(lY1,lH1);
  lZ2:=ClMulLow(lY2,lH2) xor lZ0 xor lZ1;
  lZ0H:=ClMulLow(lY0R,lH0R);
  lZ1H:=ClMulLow(lY1R,lH1R);
  lZ2H:=ClMulLow(lY2R,lH2R) xor lZ0H xor lZ1H;
  lZ0H:=Reverse64(lZ0H) shr 1;
  lZ1H:=Reverse64(lZ1H) shr 1;
  lZ2H:=Reverse64(lZ2H) shr 1;
  lV0:=lZ0;
  lV1:=lZ0H xor lZ2;
  lV2:=lZ1 xor lZ2H;
  lV3:=lZ1H;
  lV3:=(lV3 shl 1) or (lV2 shr 63);
  lV2:=(lV2 shl 1) or (lV1 shr 63);
  lV1:=(lV1 shl 1) or (lV0 shr 63);
  lV0:=lV0 shl 1;
  // Reduction modulo x^128 + x^7 + x^2 + x + 1
  lV2:=lV2 xor lV0 xor (lV0 shr 1) xor (lV0 shr 2) xor (lV0 shr 7);
  lV1:=lV1 xor (lV0 shl 63) xor (lV0 shl 62) xor (lV0 shl 57);
  lV3:=lV3 xor lV1 xor (lV1 shr 1) xor (lV1 shr 2) xor (lV1 shr 7);
  lV2:=lV2 xor (lV1 shl 63) xor (lV1 shl 62) xor (lV1 shl 57);
  aLo:=lV2;
  aHi:=lV3;
end;
{$ELSE}
const
  GHashReduction = QWord($E100000000000000);


{$push}{$R-}{$Q-}
// Add the product of the 64 bits of aX (most significant first) and aV to aZ, shifting aV along
procedure MulWord(aX: QWord; var aZHi, aZLo, aVHi, aVLo: QWord);

var
  I: Integer;
  lMask, lLow: QWord;

begin
  for I:=63 downto 0 do
    begin
    lMask:=QWord(0)-((aX shr I) and 1);
    aZHi:=aZHi xor (aVHi and lMask);
    aZLo:=aZLo xor (aVLo and lMask);
    lLow:=QWord(0)-(aVLo and 1);
    aVLo:=(aVLo shr 1) or (aVHi shl 63);
    aVHi:=(aVHi shr 1) xor (GHashReduction and lLow);
    end;
end;
{$pop}


procedure TAESGCM.HashMul(var aHi, aLo: QWord);

var
  lZHi, lZLo, lVHi, lVLo: QWord;

begin
  lZHi:=0;
  lZLo:=0;
  lVHi:=FHashKeyHi;
  lVLo:=FHashKeyLo;
  MulWord(aHi,lZHi,lZLo,lVHi,lVLo);
  MulWord(aLo,lZHi,lZLo,lVHi,lVLo);
  aHi:=lZHi;
  aLo:=lZLo;
end;
{$ENDIF}


procedure TAESGCM.HashUpdate(var aHi, aLo: QWord; aData: PByte; aLen: SizeInt);

var
  lBlock: TAESBlock;
{$IFDEF GHASHCLMUL}
  lState: TGHashValue;
  lJob: TGHashJob;
  lBlocks: SizeInt;
{$ENDIF}

begin
{$IFDEF GHASHCLMUL}
  if FCLMul then
    begin
    lState.Lo:=aLo;
    lState.Hi:=aHi;
    lJob:=Default(TGHashJob);
    lJob.Powers:=@FHashPowers;
    lJob.State:=@lState;
    lBlocks:=aLen div AESBlockSize;
    if lBlocks>0 then
      begin
      lJob.Data:=aData;
      lJob.Blocks:=lBlocks;
      CLMulGHashBlocks(lJob);
      Inc(aData,lBlocks*AESBlockSize);
      Dec(aLen,lBlocks*AESBlockSize);
      end;
    if aLen>0 then
      begin
      FillChar(lBlock,SizeOf(lBlock),0);
      Move(aData^,lBlock,aLen);
      lJob.Data:=@lBlock;
      lJob.Blocks:=1;
      CLMulGHashBlocks(lJob);
      FillChar(lBlock,SizeOf(lBlock),0);
      end;
    aLo:=lState.Lo;
    aHi:=lState.Hi;
    Exit;
    end;
{$ENDIF}
  while aLen>=AESBlockSize do
    begin
    aHi:=aHi xor LoadBE64(aData);
    aLo:=aLo xor LoadBE64(aData+8);
    HashMul(aHi,aLo);
    Inc(aData,AESBlockSize);
    Dec(aLen,AESBlockSize);
    end;
  if aLen>0 then
    begin
    FillChar(lBlock,SizeOf(lBlock),0);
    Move(aData^,lBlock,aLen);
    aHi:=aHi xor LoadBE64(@lBlock[0]);
    aLo:=aLo xor LoadBE64(@lBlock[8]);
    HashMul(aHi,aLo);
    FillChar(lBlock,SizeOf(lBlock),0);
    end;
end;


procedure TAESGCM.HashLengths(var aHi, aLo: QWord; aLen1, aLen2: SizeInt);

var
  lBlock: TAESBlock;

begin
  if FCLMul then
    begin
    StoreBE64(QWord(aLen1)*8,@lBlock[0]);
    StoreBE64(QWord(aLen2)*8,@lBlock[8]);
    HashUpdate(aHi,aLo,@lBlock,AESBlockSize);
    Exit;
    end;
  aHi:=aHi xor (QWord(aLen1)*8);
  aLo:=aLo xor (QWord(aLen2)*8);
  HashMul(aHi,aLo);
end;


procedure TAESGCM.CounterBlock0(aNonce: PByte; aNonceLen: SizeInt; out aJ0: TAESBlock);

var
  lHi, lLo: QWord;

begin
  if aNonceLen=12 then
    begin
    Move(aNonce^,aJ0,12);
    aJ0[12]:=0;
    aJ0[13]:=0;
    aJ0[14]:=0;
    aJ0[15]:=1;
    end
  else
    begin
    lHi:=0;
    lLo:=0;
    HashUpdate(lHi,lLo,aNonce,aNonceLen);
    HashLengths(lHi,lLo,0,aNonceLen);
    StoreBE64(lHi,@aJ0[0]);
    StoreBE64(lLo,@aJ0[8]);
    end;
end;


{$push}{$R-}{$Q-}
procedure TAESGCM.CounterCrypt(const aJ0: TAESBlock; aIn, aOut: PByte; aLen: SizeInt);

var
  I: Integer;
  lBlocks: SizeInt;
  lCounter: DWord;
  lCounterBlock, lStream: TAESBlock;

begin
  lCounterBlock:=aJ0;
  lCounter:=(DWord(aJ0[12]) shl 24) or (DWord(aJ0[13]) shl 16) or (DWord(aJ0[14]) shl 8) or aJ0[15];
  Inc(lCounter);
  lCounterBlock[12]:=Byte(lCounter shr 24);
  lCounterBlock[13]:=Byte(lCounter shr 16);
  lCounterBlock[14]:=Byte(lCounter shr 8);
  lCounterBlock[15]:=Byte(lCounter);
  lBlocks:=aLen div AESBlockSize;
  if lBlocks>0 then
    begin
    FAES.EncryptCounter(lCounterBlock,aIn,aOut,lBlocks);
    Inc(aIn,lBlocks*AESBlockSize);
    Inc(aOut,lBlocks*AESBlockSize);
    Dec(aLen,lBlocks*AESBlockSize);
    end;
  if aLen>0 then
    begin
    FAES.EncryptBlock(lCounterBlock,lStream);
    for I:=0 to aLen-1 do
      aOut[I]:=aIn[I] xor lStream[I];
    FillChar(lStream,SizeOf(lStream),0);
    end;
  FillChar(lCounterBlock,SizeOf(lCounterBlock),0);
end;
{$pop}


procedure TAESGCM.ComputeTag(const aJ0: TAESBlock; aAD: PByte; aADLen: SizeInt; aCipher: PByte; aCipherLen: SizeInt;
  out aTag: TAESBlock);

var
  lHi, lLo: QWord;
  lMask: TAESBlock;
  I: Integer;

begin
  lHi:=0;
  lLo:=0;
  HashUpdate(lHi,lLo,aAD,aADLen);
  HashUpdate(lHi,lLo,aCipher,aCipherLen);
  HashLengths(lHi,lLo,aADLen,aCipherLen);
  StoreBE64(lHi,@aTag[0]);
  StoreBE64(lLo,@aTag[8]);
  FAES.EncryptBlock(aJ0,lMask);
  for I:=0 to AESBlockSize-1 do
    aTag[I]:=aTag[I] xor lMask[I];
  FillChar(lMask,SizeOf(lMask),0);
end;


procedure TAESGCM.CheckLengths(aNonceLen, aADLen, aDataLen: SizeInt; aMaxDataLen: Int64);

begin
  if (aNonceLen<1) or (Int64(aNonceLen)>AESGCMMaxAD) then
    Raise EAESGCM.CreateFmt(SErrNonceLength,[aNonceLen]);
  if (aADLen<0) or (Int64(aADLen)>AESGCMMaxAD) then
    Raise EAESGCM.CreateFmt(SErrDataLength,[aADLen]);
  if (aDataLen<0) or (Int64(aDataLen)>aMaxDataLen) then
    Raise EAESGCM.CreateFmt(SErrDataLength,[aDataLen]);
end;


procedure TAESGCM.Init(aKey: PByte; aKeyLen: SizeInt);

var
  lZero: TAESBlock;

begin
  FAES.Init(aKey,aKeyLen);
  FillChar(lZero,SizeOf(lZero),0);
  FAES.EncryptBlock(lZero,lZero);
  FHashKeyHi:=LoadBE64(@lZero[0]);
  FHashKeyLo:=LoadBE64(@lZero[8]);
  FillChar(lZero,SizeOf(lZero),0);
  InitHashPowers;
end;


procedure TAESGCM.InitHashPowers;

var
  I: Integer;
  lValue: TGHashValue;
  lZero: TAESBlock;

begin
  FillChar(FHashPowers,SizeOf(FHashPowers),0);
  FCLMul:={$IFDEF GHASHCLMUL}FAES.Hardware{$ELSE}False{$ENDIF};
  if not FCLMul then
    Exit;
  lValue.Lo:=FHashKeyLo;
  lValue.Hi:=FHashKeyHi;
  Move(lValue,FHashPowers[0],SizeOf(lValue));
  FillChar(lZero,SizeOf(lZero),0);
  for I:=1 to 3 do
    begin
    HashUpdate(lValue.Hi,lValue.Lo,@lZero,AESBlockSize);
    Move(lValue,FHashPowers[I*SizeOf(lValue)],SizeOf(lValue));
    end;
  FillChar(lValue,SizeOf(lValue),0);
end;


procedure TAESGCM.Init(const aKey: TBytes);

begin
  Init(PByte(aKey),Length(aKey));
end;


procedure TAESGCM.Seal(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte;
  aDataLen: SizeInt; aOut: PByte);

var
  lJ0, lTag: TAESBlock;

begin
  CheckLengths(aNonceLen,aADLen,aDataLen,AESGCMMaxData);
  CounterBlock0(aNonce,aNonceLen,lJ0);
  CounterCrypt(lJ0,aData,aOut,aDataLen);
  ComputeTag(lJ0,aAD,aADLen,aOut,aDataLen,lTag);
  Move(lTag,aOut[aDataLen],AESGCMTagSize);
  FillChar(lJ0,SizeOf(lJ0),0);
end;


function TAESGCM.Open(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte;
  aDataLen: SizeInt; aOut: PByte): Boolean;

var
  lJ0, lTag: TAESBlock;
  lCipherLen: SizeInt;

begin
  CheckLengths(aNonceLen,aADLen,aDataLen,AESGCMMaxData+AESGCMTagSize);
  if aDataLen<AESGCMTagSize then
    Exit(False);
  lCipherLen:=aDataLen-AESGCMTagSize;
  CounterBlock0(aNonce,aNonceLen,lJ0);
  ComputeTag(lJ0,aAD,aADLen,aData,lCipherLen,lTag);
  Result:=ConstantTimeEqual(@lTag,aData+lCipherLen,AESGCMTagSize);
  if Result then
    CounterCrypt(lJ0,aData,aOut,lCipherLen)
  else if lCipherLen>0 then
    FillChar(aOut^,lCipherLen,0);
  FillChar(lJ0,SizeOf(lJ0),0);
end;


function TAESGCM.Seal(const aNonce, aAD, aData: TBytes): TBytes;

begin
  Result:=[];
  SetLength(Result,Length(aData)+AESGCMTagSize);
  Seal(PByte(aNonce),Length(aNonce),PByte(aAD),Length(aAD),PByte(aData),Length(aData),PByte(Result));
end;


function TAESGCM.Open(const aNonce, aAD, aData: TBytes; out aPlain: TBytes): Boolean;

begin
  aPlain:=[];
  if Length(aData)<AESGCMTagSize then
    Exit(False);
  SetLength(aPlain,Length(aData)-AESGCMTagSize);
  Result:=Open(PByte(aNonce),Length(aNonce),PByte(aAD),Length(aAD),PByte(aData),Length(aData),PByte(aPlain));
  if not Result then
    aPlain:=[];
end;


procedure TAESGCM.Clear;

begin
  FAES.Clear;
  FHashKeyHi:=0;
  FHashKeyLo:=0;
  FCLMul:=False;
  FillChar(FHashPowers,SizeOf(FHashPowers),0);
end;


end.
