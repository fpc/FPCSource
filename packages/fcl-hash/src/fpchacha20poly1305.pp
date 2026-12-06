{
  This file is part of the Free Component Library.
  Copyright (c) 2026 by the Free Pascal team.

  ChaCha20, Poly1305 and the ChaCha20-Poly1305 AEAD construction (RFC 8439).

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpchacha20poly1305;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

const
  ChaCha20KeySize = 32;
  ChaCha20NonceSize = 12;
  ChaCha20BlockSize = 64;
  Poly1305KeySize = 32;
  Poly1305TagSize = 16;
  // Largest plaintext of one ChaCha20-Poly1305 message: 2^32-1 key stream blocks (RFC 8439 section 2.8).
  ChaCha20Poly1305MaxData = Int64(274877906880);

type
  EChaCha20Poly1305 = class(Exception);

  TChaCha20Key = array[0..ChaCha20KeySize-1] of Byte;
  TChaCha20Nonce = array[0..ChaCha20NonceSize-1] of Byte;
  TChaCha20Block = array[0..ChaCha20BlockSize-1] of Byte;
  TPoly1305Key = array[0..Poly1305KeySize-1] of Byte;
  TPoly1305Tag = array[0..Poly1305TagSize-1] of Byte;

  { TChaCha20 }

  TChaCha20 = record
    // Key stream block aCounter of aKey and aNonce.
    class procedure Block(const aKey: TChaCha20Key; aCounter: DWord; const aNonce: TChaCha20Nonce;
      out aBlock: TChaCha20Block); static;
    // XOR aLen bytes of aIn with the key stream starting at block aCounter into aOut. aOut may be aIn.
    // EChaCha20Poly1305 when aLen is negative or needs a block counter beyond 2^32-1.
    class procedure Crypt(const aKey: TChaCha20Key; aCounter: DWord; const aNonce: TChaCha20Nonce;
      aIn, aOut: PByte; aLen: SizeInt); static;
  end;

  { TPoly1305 }

  TPoly1305 = record
  private
    FR: array[0..4] of DWord;
    FH: array[0..4] of DWord;
    FPad: array[0..3] of DWord;
    FBuffer: array[0..15] of Byte;
    FBufferLen: Longint;
    procedure Blocks(aData: PByte; aLen: SizeInt; aHighBit: DWord);
  public
    // Start a MAC with the one-time key aKey.
    procedure Init(const aKey: TPoly1305Key);
    // Add aLen bytes at aData.
    procedure Update(aData: PByte; aLen: SizeInt);
    // Tag of the data added since Init; wipes the state.
    procedure Final(out aTag: TPoly1305Tag);
    // Tag of aLen bytes at aData with the one-time key aKey.
    class procedure Mac(const aKey: TPoly1305Key; aData: PByte; aLen: SizeInt; out aTag: TPoly1305Tag); static;
  end;

  { TChaCha20Poly1305 }

  TChaCha20Poly1305 = record
  private
    FKey: TChaCha20Key;
    FHasKey: Boolean;
    procedure CheckArguments(aNonceLen, aADLen, aDataLen: SizeInt; aMaxDataLen: Int64);
    procedure ComputeTag(const aNonce: TChaCha20Nonce; aAD: PByte; aADLen: SizeInt; aCipher: PByte;
      aCipherLen: SizeInt; out aTag: TPoly1305Tag);
  public
    // Set the key of aKeyLen bytes at aKey. EChaCha20Poly1305 when aKeyLen is not ChaCha20KeySize.
    procedure Init(aKey: PByte; aKeyLen: SizeInt); overload;
    // Set the key aKey. EChaCha20Poly1305 when it is not ChaCha20KeySize bytes.
    procedure Init(const aKey: TBytes); overload;
    // Encrypt aDataLen bytes of aData into aOut, followed by the Poly1305TagSize-byte tag.
    // aOut has room for aDataLen+Poly1305TagSize bytes and may be aData. aNonceLen must be ChaCha20NonceSize,
    // aDataLen at most ChaCha20Poly1305MaxData.
    procedure Seal(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte; aDataLen: SizeInt;
      aOut: PByte); overload;
    // Decrypt aDataLen bytes (ciphertext followed by the tag) into aOut, which has room for aDataLen-Poly1305TagSize
    // bytes and may be aData. False, with aOut zeroed, when aDataLen is below Poly1305TagSize or the tag does not match.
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
  SErrKeySize = 'Invalid ChaCha20-Poly1305 key size: %d bytes';
  SErrNotInitialized = 'ChaCha20-Poly1305 key not initialized';
  SErrNonceLength = 'Invalid ChaCha20-Poly1305 nonce length: %d';
  SErrDataLength = 'Invalid ChaCha20-Poly1305 data length: %d';

const
  Mask26 = $3FFFFFF;

type
  TChaCha20State = array[0..15] of DWord;


// Little-endian 32-bit value at aData
function LoadLE32(aData: PByte): DWord; inline;

begin
  Result:=DWord(aData[0]) or (DWord(aData[1]) shl 8) or (DWord(aData[2]) shl 16) or (DWord(aData[3]) shl 24);
end;


// Store aValue little-endian at aData
procedure StoreLE32(aValue: DWord; aData: PByte); inline;

begin
  aData[0]:=Byte(aValue);
  aData[1]:=Byte(aValue shr 8);
  aData[2]:=Byte(aValue shr 16);
  aData[3]:=Byte(aValue shr 24);
end;


{$push}{$R-}{$Q-}
// ChaCha20 quarter round on the words aA, aB, aC, aD of aState
procedure QuarterRound(var aState: TChaCha20State; aA, aB, aC, aD: Integer); inline;

begin
  aState[aA]:=aState[aA]+aState[aB];
  aState[aD]:=RolDWord(aState[aD] xor aState[aA],16);
  aState[aC]:=aState[aC]+aState[aD];
  aState[aB]:=RolDWord(aState[aB] xor aState[aC],12);
  aState[aA]:=aState[aA]+aState[aB];
  aState[aD]:=RolDWord(aState[aD] xor aState[aA],8);
  aState[aC]:=aState[aC]+aState[aD];
  aState[aB]:=RolDWord(aState[aB] xor aState[aC],7);
end;


class procedure TChaCha20.Block(const aKey: TChaCha20Key; aCounter: DWord; const aNonce: TChaCha20Nonce;
  out aBlock: TChaCha20Block);

var
  I: Integer;
  lInput, lState: TChaCha20State;

begin
  lInput[0]:=$61707865;
  lInput[1]:=$3320646E;
  lInput[2]:=$79622D32;
  lInput[3]:=$6B206574;
  for I:=0 to 7 do
    lInput[4+I]:=LoadLE32(@aKey[4*I]);
  lInput[12]:=aCounter;
  for I:=0 to 2 do
    lInput[13+I]:=LoadLE32(@aNonce[4*I]);
  lState:=lInput;
  for I:=1 to 10 do
    begin
    QuarterRound(lState,0,4,8,12);
    QuarterRound(lState,1,5,9,13);
    QuarterRound(lState,2,6,10,14);
    QuarterRound(lState,3,7,11,15);
    QuarterRound(lState,0,5,10,15);
    QuarterRound(lState,1,6,11,12);
    QuarterRound(lState,2,7,8,13);
    QuarterRound(lState,3,4,9,14);
    end;
  for I:=0 to 15 do
    StoreLE32(lState[I]+lInput[I],@aBlock[4*I]);
  FillChar(lInput,SizeOf(lInput),0);
  FillChar(lState,SizeOf(lState),0);
end;
{$pop}


class procedure TChaCha20.Crypt(const aKey: TChaCha20Key; aCounter: DWord; const aNonce: TChaCha20Nonce;
  aIn, aOut: PByte; aLen: SizeInt);

var
  I, lCount: Longint;
  lStream: TChaCha20Block;

begin
  if (aLen<0) or (Int64(aLen)>(Int64(High(DWord))-aCounter+1)*ChaCha20BlockSize) then
    Raise EChaCha20Poly1305.CreateFmt(SErrDataLength,[aLen]);
  while aLen>0 do
    begin
    Block(aKey,aCounter,aNonce,lStream);
    if aLen>ChaCha20BlockSize then
      lCount:=ChaCha20BlockSize
    else
      lCount:=aLen;
    for I:=0 to lCount-1 do
      aOut[I]:=aIn[I] xor lStream[I];
    Inc(aIn,lCount);
    Inc(aOut,lCount);
    Dec(aLen,lCount);
    if aLen>0 then
      Inc(aCounter);
    end;
  FillChar(lStream,SizeOf(lStream),0);
end;


procedure TPoly1305.Init(const aKey: TPoly1305Key);

var
  I: Integer;

begin
  // r with the bits cleared that RFC 8439 section 2.5 clamps, in 26-bit limbs
  FR[0]:=LoadLE32(@aKey[0]) and $3FFFFFF;
  FR[1]:=(LoadLE32(@aKey[3]) shr 2) and $3FFFF03;
  FR[2]:=(LoadLE32(@aKey[6]) shr 4) and $3FFC0FF;
  FR[3]:=(LoadLE32(@aKey[9]) shr 6) and $3F03FFF;
  FR[4]:=(LoadLE32(@aKey[12]) shr 8) and $00FFFFF;
  for I:=0 to 4 do
    FH[I]:=0;
  for I:=0 to 3 do
    FPad[I]:=LoadLE32(@aKey[16+4*I]);
  FBufferLen:=0;
end;


procedure TPoly1305.Blocks(aData: PByte; aLen: SizeInt; aHighBit: DWord);

var
  lR0, lR1, lR2, lR3, lR4, lS1, lS2, lS3, lS4: DWord;
  lH0, lH1, lH2, lH3, lH4, lC: DWord;
  lD0, lD1, lD2, lD3, lD4: QWord;

begin
  lR0:=FR[0];
  lR1:=FR[1];
  lR2:=FR[2];
  lR3:=FR[3];
  lR4:=FR[4];
  lS1:=lR1*5;
  lS2:=lR2*5;
  lS3:=lR3*5;
  lS4:=lR4*5;
  lH0:=FH[0];
  lH1:=FH[1];
  lH2:=FH[2];
  lH3:=FH[3];
  lH4:=FH[4];
  while aLen>=16 do
    begin
    lH0:=lH0+(LoadLE32(aData) and Mask26);
    lH1:=lH1+((LoadLE32(aData+3) shr 2) and Mask26);
    lH2:=lH2+((LoadLE32(aData+6) shr 4) and Mask26);
    lH3:=lH3+((LoadLE32(aData+9) shr 6) and Mask26);
    lH4:=lH4+((LoadLE32(aData+12) shr 8) or aHighBit);
    lD0:=QWord(lH0)*lR0+QWord(lH1)*lS4+QWord(lH2)*lS3+QWord(lH3)*lS2+QWord(lH4)*lS1;
    lD1:=QWord(lH0)*lR1+QWord(lH1)*lR0+QWord(lH2)*lS4+QWord(lH3)*lS3+QWord(lH4)*lS2;
    lD2:=QWord(lH0)*lR2+QWord(lH1)*lR1+QWord(lH2)*lR0+QWord(lH3)*lS4+QWord(lH4)*lS3;
    lD3:=QWord(lH0)*lR3+QWord(lH1)*lR2+QWord(lH2)*lR1+QWord(lH3)*lR0+QWord(lH4)*lS4;
    lD4:=QWord(lH0)*lR4+QWord(lH1)*lR3+QWord(lH2)*lR2+QWord(lH3)*lR1+QWord(lH4)*lR0;
    lC:=DWord(lD0 shr 26);
    lH0:=DWord(lD0) and Mask26;
    lD1:=lD1+lC;
    lC:=DWord(lD1 shr 26);
    lH1:=DWord(lD1) and Mask26;
    lD2:=lD2+lC;
    lC:=DWord(lD2 shr 26);
    lH2:=DWord(lD2) and Mask26;
    lD3:=lD3+lC;
    lC:=DWord(lD3 shr 26);
    lH3:=DWord(lD3) and Mask26;
    lD4:=lD4+lC;
    lC:=DWord(lD4 shr 26);
    lH4:=DWord(lD4) and Mask26;
    lH0:=lH0+lC*5;
    lC:=lH0 shr 26;
    lH0:=lH0 and Mask26;
    lH1:=lH1+lC;
    Inc(aData,16);
    Dec(aLen,16);
    end;
  FH[0]:=lH0;
  FH[1]:=lH1;
  FH[2]:=lH2;
  FH[3]:=lH3;
  FH[4]:=lH4;
end;


procedure TPoly1305.Update(aData: PByte; aLen: SizeInt);

var
  lCount: Longint;
  lFull: SizeInt;

begin
  if FBufferLen>0 then
    begin
    lCount:=16-FBufferLen;
    if lCount>aLen then
      lCount:=aLen;
    Move(aData^,FBuffer[FBufferLen],lCount);
    Inc(FBufferLen,lCount);
    Inc(aData,lCount);
    Dec(aLen,lCount);
    if FBufferLen<16 then
      Exit;
    Blocks(@FBuffer,16,1 shl 24);
    FBufferLen:=0;
    end;
  lFull:=aLen and not 15;
  if lFull>0 then
    begin
    Blocks(aData,lFull,1 shl 24);
    Inc(aData,lFull);
    Dec(aLen,lFull);
    end;
  if aLen>0 then
    begin
    Move(aData^,FBuffer,aLen);
    FBufferLen:=aLen;
    end;
end;


{$push}{$R-}{$Q-}
procedure TPoly1305.Final(out aTag: TPoly1305Tag);

var
  lH0, lH1, lH2, lH3, lH4, lC, lMask: DWord;
  lG0, lG1, lG2, lG3, lG4: DWord;
  lF: QWord;

begin
  if FBufferLen>0 then
    begin
    FBuffer[FBufferLen]:=1;
    FillChar(FBuffer[FBufferLen+1],15-FBufferLen,0);
    Blocks(@FBuffer,16,0);
    end;
  lH0:=FH[0];
  lH1:=FH[1];
  lH2:=FH[2];
  lH3:=FH[3];
  lH4:=FH[4];
  lC:=lH1 shr 26;
  lH1:=lH1 and Mask26;
  lH2:=lH2+lC;
  lC:=lH2 shr 26;
  lH2:=lH2 and Mask26;
  lH3:=lH3+lC;
  lC:=lH3 shr 26;
  lH3:=lH3 and Mask26;
  lH4:=lH4+lC;
  lC:=lH4 shr 26;
  lH4:=lH4 and Mask26;
  lH0:=lH0+lC*5;
  lC:=lH0 shr 26;
  lH0:=lH0 and Mask26;
  lH1:=lH1+lC;
  // h-p, selected when it is not negative
  lG0:=lH0+5;
  lC:=lG0 shr 26;
  lG0:=lG0 and Mask26;
  lG1:=lH1+lC;
  lC:=lG1 shr 26;
  lG1:=lG1 and Mask26;
  lG2:=lH2+lC;
  lC:=lG2 shr 26;
  lG2:=lG2 and Mask26;
  lG3:=lH3+lC;
  lC:=lG3 shr 26;
  lG3:=lG3 and Mask26;
  lG4:=lH4+lC-(1 shl 26);
  lMask:=(lG4 shr 31)-1;
  lH0:=(lH0 and not lMask) or (lG0 and lMask);
  lH1:=(lH1 and not lMask) or (lG1 and lMask);
  lH2:=(lH2 and not lMask) or (lG2 and lMask);
  lH3:=(lH3 and not lMask) or (lG3 and lMask);
  lH4:=(lH4 and not lMask) or (lG4 and lMask);
  // h mod 2^128 in 32-bit words, then plus s
  lH0:=lH0 or (lH1 shl 26);
  lH1:=(lH1 shr 6) or (lH2 shl 20);
  lH2:=(lH2 shr 12) or (lH3 shl 14);
  lH3:=(lH3 shr 18) or (lH4 shl 8);
  lF:=QWord(lH0)+FPad[0];
  StoreLE32(DWord(lF),@aTag[0]);
  lF:=QWord(lH1)+FPad[1]+(lF shr 32);
  StoreLE32(DWord(lF),@aTag[4]);
  lF:=QWord(lH2)+FPad[2]+(lF shr 32);
  StoreLE32(DWord(lF),@aTag[8]);
  lF:=QWord(lH3)+FPad[3]+(lF shr 32);
  StoreLE32(DWord(lF),@aTag[12]);
  FillChar(Self,SizeOf(Self),0);
end;
{$pop}


class procedure TPoly1305.Mac(const aKey: TPoly1305Key; aData: PByte; aLen: SizeInt; out aTag: TPoly1305Tag);

var
  lPoly: TPoly1305;

begin
  lPoly.Init(aKey);
  lPoly.Update(aData,aLen);
  lPoly.Final(aTag);
end;


procedure TChaCha20Poly1305.CheckArguments(aNonceLen, aADLen, aDataLen: SizeInt; aMaxDataLen: Int64);

begin
  if not FHasKey then
    Raise EChaCha20Poly1305.Create(SErrNotInitialized);
  if aNonceLen<>ChaCha20NonceSize then
    Raise EChaCha20Poly1305.CreateFmt(SErrNonceLength,[aNonceLen]);
  if aADLen<0 then
    Raise EChaCha20Poly1305.CreateFmt(SErrDataLength,[aADLen]);
  if (aDataLen<0) or (Int64(aDataLen)>aMaxDataLen) then
    Raise EChaCha20Poly1305.CreateFmt(SErrDataLength,[aDataLen]);
end;


procedure TChaCha20Poly1305.ComputeTag(const aNonce: TChaCha20Nonce; aAD: PByte; aADLen: SizeInt; aCipher: PByte;
  aCipherLen: SizeInt; out aTag: TPoly1305Tag);

const
  Zeros: array[0..15] of Byte = (0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0);

var
  lBlock: TChaCha20Block;
  lKey: TPoly1305Key;
  lLengths: array[0..15] of Byte;
  lPoly: TPoly1305;

begin
  TChaCha20.Block(FKey,0,aNonce,lBlock);
  Move(lBlock,lKey,Poly1305KeySize);
  lPoly.Init(lKey);
  lPoly.Update(aAD,aADLen);
  lPoly.Update(@Zeros,(16-(aADLen and 15)) and 15);
  lPoly.Update(aCipher,aCipherLen);
  lPoly.Update(@Zeros,(16-(aCipherLen and 15)) and 15);
  FillChar(lLengths,SizeOf(lLengths),0);
  StoreLE32(DWord(aADLen),@lLengths[0]);
  StoreLE32(DWord(QWord(aADLen) shr 32),@lLengths[4]);
  StoreLE32(DWord(aCipherLen),@lLengths[8]);
  StoreLE32(DWord(QWord(aCipherLen) shr 32),@lLengths[12]);
  lPoly.Update(@lLengths,SizeOf(lLengths));
  lPoly.Final(aTag);
  FillChar(lBlock,SizeOf(lBlock),0);
  FillChar(lKey,SizeOf(lKey),0);
end;


procedure TChaCha20Poly1305.Init(aKey: PByte; aKeyLen: SizeInt);

begin
  if aKeyLen<>ChaCha20KeySize then
    begin
    Clear;
    Raise EChaCha20Poly1305.CreateFmt(SErrKeySize,[aKeyLen]);
    end;
  Move(aKey^,FKey,ChaCha20KeySize);
  FHasKey:=True;
end;


procedure TChaCha20Poly1305.Init(const aKey: TBytes);

begin
  Init(PByte(aKey),Length(aKey));
end;


procedure TChaCha20Poly1305.Seal(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte;
  aDataLen: SizeInt; aOut: PByte);

var
  lNonce: TChaCha20Nonce;
  lTag: TPoly1305Tag;

begin
  CheckArguments(aNonceLen,aADLen,aDataLen,ChaCha20Poly1305MaxData);
  Move(aNonce^,lNonce,ChaCha20NonceSize);
  TChaCha20.Crypt(FKey,1,lNonce,aData,aOut,aDataLen);
  ComputeTag(lNonce,aAD,aADLen,aOut,aDataLen,lTag);
  Move(lTag,aOut[aDataLen],Poly1305TagSize);
end;


function TChaCha20Poly1305.Open(aNonce: PByte; aNonceLen: SizeInt; aAD: PByte; aADLen: SizeInt; aData: PByte;
  aDataLen: SizeInt; aOut: PByte): Boolean;

var
  lNonce: TChaCha20Nonce;
  lTag: TPoly1305Tag;
  lCipherLen: SizeInt;

begin
  CheckArguments(aNonceLen,aADLen,aDataLen,ChaCha20Poly1305MaxData+Poly1305TagSize);
  if aDataLen<Poly1305TagSize then
    Exit(False);
  lCipherLen:=aDataLen-Poly1305TagSize;
  Move(aNonce^,lNonce,ChaCha20NonceSize);
  ComputeTag(lNonce,aAD,aADLen,aData,lCipherLen,lTag);
  Result:=ConstantTimeEqual(@lTag,aData+lCipherLen,Poly1305TagSize);
  if Result then
    TChaCha20.Crypt(FKey,1,lNonce,aData,aOut,lCipherLen)
  else if lCipherLen>0 then
    FillChar(aOut^,lCipherLen,0);
end;


function TChaCha20Poly1305.Seal(const aNonce, aAD, aData: TBytes): TBytes;

begin
  Result:=[];
  SetLength(Result,Length(aData)+Poly1305TagSize);
  Seal(PByte(aNonce),Length(aNonce),PByte(aAD),Length(aAD),PByte(aData),Length(aData),PByte(Result));
end;


function TChaCha20Poly1305.Open(const aNonce, aAD, aData: TBytes; out aPlain: TBytes): Boolean;

begin
  aPlain:=[];
  if Length(aData)<Poly1305TagSize then
    Exit(False);
  SetLength(aPlain,Length(aData)-Poly1305TagSize);
  Result:=Open(PByte(aNonce),Length(aNonce),PByte(aAD),Length(aAD),PByte(aData),Length(aData),PByte(aPlain));
  if not Result then
    aPlain:=[];
end;


procedure TChaCha20Poly1305.Clear;

begin
  FillChar(FKey,SizeOf(FKey),0);
  FHasKey:=False;
end;


end.
