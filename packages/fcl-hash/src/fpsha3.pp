{
  This file is part of the Free Component Library.
  Copyright (c) 2026 by the Free Pascal team.

  SHA-3 hash functions and SHAKE extendable-output functions (FIPS 202).

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpsha3;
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
  SHA3_224DigestSize = 28;
  SHA3_256DigestSize = 32;
  SHA3_384DigestSize = 48;
  SHA3_512DigestSize = 64;
  Shake128Rate = 168;
  Shake256Rate = 136;

type
  ESHA3 = class(Exception);

  TKeccakState = array[0..24] of QWord;
  TSHA3Kind = (sha3_224, sha3_256, sha3_384, sha3_512);
  TShakeKind = (shake128, shake256);

  { TKeccakSponge }

  // Sponge construction on Keccak-f[1600] with byte-oriented input and output.
  TKeccakSponge = record
  private
    FState: TKeccakState;
    FRate: Integer;
    FPos: Integer;
    FDomain: Byte;
    FSqueezing: Boolean;
    procedure CheckInit;
    procedure Pad;
  public
    // Empty sponge with aRate bytes per block (a multiple of 8, at most 192) and the domain bits aDomain, which
    // include the first padding bit (SHA-3: $06, SHAKE: $1F).
    procedure Init(aRate: Integer; aDomain: Byte);
    // Absorbs aLen bytes of aData. ESHA3 after the first Squeeze or for a negative aLen.
    procedure Absorb(aData: PByte; aLen: SizeInt);
    // Writes the next aLen output bytes to aOut; the first call pads the input. ESHA3 for a negative aLen.
    procedure Squeeze(aOut: PByte; aLen: SizeInt);
    // Zeroes the state; Init is needed before the next use.
    procedure Clear;
    // Bytes per block.
    property Rate: Integer read FRate;
  end;

  { TSHA3 }

  // SHA3-224, SHA3-256, SHA3-384 or SHA3-512.
  TSHA3 = record
  private
    FSponge: TKeccakSponge;
    FDigestSize: Integer;
  public
    // Starts a hash of kind aKind.
    procedure Init(aKind: TSHA3Kind);
    // Hashes aLen bytes of aData.
    procedure Update(aData: PByte; aLen: SizeInt); overload;
    // Hashes the bytes of aData.
    procedure Update(const aData: TBytes); overload;
    // Writes DigestSize bytes of digest to aDigest and clears the state; Init is needed before hashing again.
    procedure Final(aDigest: PByte); overload;
    // Digest of the hashed bytes; the state is cleared.
    function Final: TBytes; overload;
    // Digest of kind aKind of aData.
    class function Digest(aKind: TSHA3Kind; const aData: TBytes): TBytes; static;
    // Digest length in bytes.
    property DigestSize: Integer read FDigestSize;
  end;

  { TShake }

  // SHAKE128 or SHAKE256: absorb any input, then squeeze any number of output bytes.
  TShake = record
  private
    FSponge: TKeccakSponge;
  public
    // Starts a SHAKE of kind aKind.
    procedure Init(aKind: TShakeKind);
    // Absorbs aLen bytes of aData. ESHA3 after the first Squeeze.
    procedure Absorb(aData: PByte; aLen: SizeInt); overload;
    // Absorbs the bytes of aData. ESHA3 after the first Squeeze.
    procedure Absorb(const aData: TBytes); overload;
    // Writes the next aLen output bytes to aOut.
    procedure Squeeze(aOut: PByte; aLen: SizeInt); overload;
    // Next aLen output bytes.
    function Squeeze(aLen: Integer): TBytes; overload;
    // Zeroes the state.
    procedure Clear;
    // aOutLen output bytes of SHAKE of kind aKind over aData.
    class function Digest(aKind: TShakeKind; const aData: TBytes; aOutLen: Integer): TBytes; static;
  end;

// Applies the 24 rounds of Keccak-f[1600] to aState.
procedure KeccakF1600(var aState: TKeccakState);

implementation

resourcestring
  SErrNegativeLength = 'Negative length %d';
  SErrAbsorbAfterSqueeze = 'Input after the output of the sponge started';
  SErrNotInitialized = 'Sponge not initialized';
  SErrInvalidRate = 'Invalid sponge rate %d';

const
  RoundConstants: array[0..23] of QWord = (
    QWord($0000000000000001), QWord($0000000000008082), QWord($800000000000808A), QWord($8000000080008000),
    QWord($000000000000808B), QWord($0000000080000001), QWord($8000000080008081), QWord($8000000000008009),
    QWord($000000000000008A), QWord($0000000000000088), QWord($0000000080008009), QWord($000000008000000A),
    QWord($000000008000808B), QWord($800000000000008B), QWord($8000000000008089), QWord($8000000000008003),
    QWord($8000000000008002), QWord($8000000000000080), QWord($000000000000800A), QWord($800000008000000A),
    QWord($8000000080008081), QWord($8000000000008080), QWord($0000000080000001), QWord($8000000080008008));
  RhoOffsets: array[0..23] of Byte = (
    1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 2, 14, 27, 41, 56, 8, 25, 43, 62, 18, 39, 61, 20, 44);
  PiLanes: array[0..23] of Byte = (
    10, 7, 11, 17, 18, 3, 5, 16, 8, 21, 24, 4, 15, 23, 19, 13, 12, 2, 20, 14, 22, 9, 6, 1);
  DigestSizes: array[TSHA3Kind] of Integer = (SHA3_224DigestSize, SHA3_256DigestSize, SHA3_384DigestSize,
    SHA3_512DigestSize);
  ShakeRates: array[TShakeKind] of Integer = (Shake128Rate, Shake256Rate);
  KeccakWidth = 200;
  SHA3Domain = $06;
  ShakeDomain = $1F;


procedure KeccakF1600(var aState: TKeccakState);

var
  lRound, I: Integer;
  C0, C1, C2, C3, C4, D, T, lLane: QWord;
  B0, B1, B2, B3, B4: QWord;

begin
  for lRound:=0 to 23 do
    begin
    C0:=aState[0] xor aState[5] xor aState[10] xor aState[15] xor aState[20];
    C1:=aState[1] xor aState[6] xor aState[11] xor aState[16] xor aState[21];
    C2:=aState[2] xor aState[7] xor aState[12] xor aState[17] xor aState[22];
    C3:=aState[3] xor aState[8] xor aState[13] xor aState[18] xor aState[23];
    C4:=aState[4] xor aState[9] xor aState[14] xor aState[19] xor aState[24];
    D:=C4 xor RolQWord(C1,1);
    aState[0]:=aState[0] xor D; aState[5]:=aState[5] xor D; aState[10]:=aState[10] xor D;
    aState[15]:=aState[15] xor D; aState[20]:=aState[20] xor D;
    D:=C0 xor RolQWord(C2,1);
    aState[1]:=aState[1] xor D; aState[6]:=aState[6] xor D; aState[11]:=aState[11] xor D;
    aState[16]:=aState[16] xor D; aState[21]:=aState[21] xor D;
    D:=C1 xor RolQWord(C3,1);
    aState[2]:=aState[2] xor D; aState[7]:=aState[7] xor D; aState[12]:=aState[12] xor D;
    aState[17]:=aState[17] xor D; aState[22]:=aState[22] xor D;
    D:=C2 xor RolQWord(C4,1);
    aState[3]:=aState[3] xor D; aState[8]:=aState[8] xor D; aState[13]:=aState[13] xor D;
    aState[18]:=aState[18] xor D; aState[23]:=aState[23] xor D;
    D:=C3 xor RolQWord(C0,1);
    aState[4]:=aState[4] xor D; aState[9]:=aState[9] xor D; aState[14]:=aState[14] xor D;
    aState[19]:=aState[19] xor D; aState[24]:=aState[24] xor D;
    // Rho and pi: lane 1 moves along the pi cycle, rotated by the rho offsets.
    T:=aState[1];
    for I:=0 to 23 do
      begin
      lLane:=aState[PiLanes[I]];
      aState[PiLanes[I]]:=RolQWord(T,RhoOffsets[I]);
      T:=lLane;
      end;
    I:=0;
    while I<25 do
      begin
      B0:=aState[I]; B1:=aState[I+1]; B2:=aState[I+2]; B3:=aState[I+3]; B4:=aState[I+4];
      aState[I]:=B0 xor ((not B1) and B2);
      aState[I+1]:=B1 xor ((not B2) and B3);
      aState[I+2]:=B2 xor ((not B3) and B4);
      aState[I+3]:=B3 xor ((not B4) and B0);
      aState[I+4]:=B4 xor ((not B0) and B1);
      Inc(I,5);
      end;
    aState[0]:=aState[0] xor RoundConstants[lRound];
    end;
end;


// XORs aValue into byte aIndex of the state, bytes counted little-endian within each lane.
procedure XorStateByte(var aState: TKeccakState; aIndex: Integer; aValue: Byte); inline;

begin
  aState[aIndex shr 3]:=aState[aIndex shr 3] xor (QWord(aValue) shl ((aIndex and 7) shl 3));
end;


// Byte aIndex of the state, bytes counted little-endian within each lane.
function StateByte(const aState: TKeccakState; aIndex: Integer): Byte; inline;

begin
  Result:=Byte(aState[aIndex shr 3] shr ((aIndex and 7) shl 3));
end;


// ESHA3 when aLen is negative.
procedure CheckLength(aLen: SizeInt);

begin
  if aLen<0 then
    raise ESHA3.CreateFmt(SErrNegativeLength,[aLen]);
end;


{ TKeccakSponge }

procedure TKeccakSponge.CheckInit;

begin
  if (FRate<8) or (FRate>KeccakWidth-8) or ((FRate and 7)<>0) or (FPos<0) or (FPos>FRate) then
    raise ESHA3.Create(SErrNotInitialized);
end;


procedure TKeccakSponge.Pad;

begin
  XorStateByte(FState,FPos,FDomain);
  XorStateByte(FState,FRate-1,$80);
  KeccakF1600(FState);
  FPos:=0;
  FSqueezing:=True;
end;


procedure TKeccakSponge.Init(aRate: Integer; aDomain: Byte);

begin
  if (aRate<8) or (aRate>KeccakWidth-8) or ((aRate and 7)<>0) then
    raise ESHA3.CreateFmt(SErrInvalidRate,[aRate]);
  FillChar(FState,SizeOf(FState),0);
  FRate:=aRate;
  FPos:=0;
  FDomain:=aDomain;
  FSqueezing:=False;
end;


procedure TKeccakSponge.Absorb(aData: PByte; aLen: SizeInt);

var
  I, lCount: Integer;

begin
  CheckLength(aLen);
  CheckInit;
  if FSqueezing then
    raise ESHA3.Create(SErrAbsorbAfterSqueeze);
  while aLen>0 do
    begin
    if (FPos=0) and (aLen>=FRate) then
      begin
      for I:=0 to (FRate shr 3)-1 do
        FState[I]:=FState[I] xor LEtoN(Unaligned(PQWord(aData+8*I)^));
      KeccakF1600(FState);
      Inc(aData,FRate);
      Dec(aLen,FRate);
      end
    else
      begin
      lCount:=FRate-FPos;
      if aLen<lCount then
        lCount:=aLen;
      for I:=0 to lCount-1 do
        XorStateByte(FState,FPos+I,aData[I]);
      Inc(FPos,lCount);
      Inc(aData,lCount);
      Dec(aLen,lCount);
      if FPos=FRate then
        begin
        KeccakF1600(FState);
        FPos:=0;
        end;
      end;
    end;
end;


procedure TKeccakSponge.Squeeze(aOut: PByte; aLen: SizeInt);

var
  I, lCount: Integer;

begin
  CheckLength(aLen);
  CheckInit;
  if not FSqueezing then
    Pad;
  while aLen>0 do
    begin
    if FPos=FRate then
      begin
      KeccakF1600(FState);
      FPos:=0;
      end;
    if (FPos=0) and (aLen>=FRate) then
      begin
      for I:=0 to (FRate shr 3)-1 do
        Unaligned(PQWord(aOut+8*I)^):=NtoLE(FState[I]);
      lCount:=FRate;
      end
    else
      begin
      lCount:=FRate-FPos;
      if aLen<lCount then
        lCount:=aLen;
      for I:=0 to lCount-1 do
        aOut[I]:=StateByte(FState,FPos+I);
      end;
    Inc(FPos,lCount);
    Inc(aOut,lCount);
    Dec(aLen,lCount);
    end;
end;


procedure TKeccakSponge.Clear;

begin
  FillChar(FState,SizeOf(FState),0);
  FRate:=0;
  FPos:=0;
  FDomain:=0;
  FSqueezing:=False;
end;


{ TSHA3 }

procedure TSHA3.Init(aKind: TSHA3Kind);

begin
  FDigestSize:=DigestSizes[aKind];
  FSponge.Init(KeccakWidth-2*FDigestSize,SHA3Domain);
end;


procedure TSHA3.Update(aData: PByte; aLen: SizeInt);

begin
  FSponge.Absorb(aData,aLen);
end;


procedure TSHA3.Update(const aData: TBytes);

begin
  FSponge.Absorb(PByte(aData),Length(aData));
end;


procedure TSHA3.Final(aDigest: PByte);

begin
  FSponge.Squeeze(aDigest,FDigestSize);
  FSponge.Clear;
end;


function TSHA3.Final: TBytes;

begin
  Result:=nil;
  SetLength(Result,FDigestSize);
  Final(PByte(Result));
end;


class function TSHA3.Digest(aKind: TSHA3Kind; const aData: TBytes): TBytes;

var
  lHash: TSHA3;

begin
  lHash.Init(aKind);
  lHash.Update(aData);
  Result:=lHash.Final;
end;


{ TShake }

procedure TShake.Init(aKind: TShakeKind);

begin
  FSponge.Init(ShakeRates[aKind],ShakeDomain);
end;


procedure TShake.Absorb(aData: PByte; aLen: SizeInt);

begin
  FSponge.Absorb(aData,aLen);
end;


procedure TShake.Absorb(const aData: TBytes);

begin
  FSponge.Absorb(PByte(aData),Length(aData));
end;


procedure TShake.Squeeze(aOut: PByte; aLen: SizeInt);

begin
  FSponge.Squeeze(aOut,aLen);
end;


function TShake.Squeeze(aLen: Integer): TBytes;

begin
  CheckLength(aLen);
  Result:=nil;
  SetLength(Result,aLen);
  FSponge.Squeeze(PByte(Result),aLen);
end;


procedure TShake.Clear;

begin
  FSponge.Clear;
end;


class function TShake.Digest(aKind: TShakeKind; const aData: TBytes; aOutLen: Integer): TBytes;

var
  lShake: TShake;

begin
  lShake.Init(aKind);
  try
    lShake.Absorb(aData);
    Result:=lShake.Squeeze(aOutLen);
  finally
    lShake.Clear;
  end;
end;


end.
