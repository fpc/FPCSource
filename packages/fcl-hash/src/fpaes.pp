{
  This file is part of the Free Component Library.
  Copyright (c) 2026 by the Free Pascal team.

  AES block encryption (FIPS-197) with a bitsliced S-box: no table lookups depend on key or data.

  See the file COPYING.FPC, included in this distribution,
  for details about the copyright.

  This program is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpaes;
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
  AESBlockSize = 16;

type
  EAES = class(Exception);

  TAESBlock = array[0..AESBlockSize-1] of Byte;
  // Bit plane I holds bit I of each byte of four blocks; bit 16*B+N is byte N of block B
  TAESBitPlanes = array[0..7] of QWord;

  { TAES }

  TAES = record
  private
    FRounds: Integer;
    FHardware: Boolean;
    FRoundKeys: array[0..14] of TAESBitPlanes;
    FKeys: array[0..15*AESBlockSize-1] of Byte;
  public
    // Expand the aKeyLen bytes at aKey (16, 24 or 32) into the round keys. EAES for another length.
    procedure Init(aKey: PByte; aKeyLen: SizeInt); overload;
    // Expand aKey (16, 24 or 32 bytes) into the round keys. EAES for another length.
    procedure Init(const aKey: TBytes); overload;
    // Encrypt aCount blocks of AESBlockSize bytes from aIn into aOut. aOut may be aIn.
    procedure EncryptBlocks(aIn, aOut: PByte; aCount: SizeInt);
    // Encrypt the single block aIn into aOut.
    procedure EncryptBlock(const aIn: TAESBlock; out aOut: TAESBlock);
    // XOR aCount blocks from aIn with the encryption of successive counter blocks into aOut. aOut may be aIn.
    // The first counter block is aCounter; the last 4 bytes are a big-endian count, incremented modulo 2^32
    // per block. On return aCounter is the counter block after the last one used.
    procedure EncryptCounter(var aCounter: TAESBlock; aIn, aOut: PByte; aCount: SizeInt);
    // Decrypt aCount blocks from aIn into aOut. aOut may be aIn. Portable code, about 1 MiB/s; meant for key files.
    procedure DecryptBlocks(aIn, aOut: PByte; aCount: SizeInt);
    // Decrypt aLen bytes (a multiple of AESBlockSize) in CBC mode with the initialization vector aIV into aOut.
    // aOut may be aIn. EAES when aLen is not a multiple of AESBlockSize.
    procedure DecryptCBC(const aIV: TAESBlock; aIn, aOut: PByte; aLen: SizeInt);
    // Wipe the round keys.
    procedure Clear;
    // Number of rounds: 10, 12 or 14; 0 before Init.
    property Rounds: Integer read FRounds;
    // True when Init selected the AES-NI code.
    property Hardware: Boolean read FHardware;
  end;

var
  // Use AES-NI, and PCLMULQDQ in fpaesgcm, when the CPU has them. Read by TAES.Init.
  AESUseHardware: Boolean = True;

// True when the CPU has AES-NI, PCLMULQDQ and SSSE3 and this unit has code for them.
function AESHardwareAvailable: Boolean;

implementation

{$IF defined(CPUX86_64) and not defined(AESPASCAL)}
  {$DEFINE AESNI}
{$ENDIF}

{$IFDEF AESNI}
{$IFDEF FPC_DOTTEDUNITS}
uses
  System.CPU;
{$ELSE FPC_DOTTEDUNITS}
uses
  cpu;
{$ENDIF FPC_DOTTEDUNITS}

{$i aesx86_64.inc}
{$ENDIF}

resourcestring
  SErrKeySize = 'Invalid AES key size: %d bytes';
  SErrNotInitialized = 'AES key not initialized';
  SErrBlockCount = 'Invalid AES block count: %d';
  SErrCBCLength = 'AES-CBC data length %d is not a multiple of the block size';

const
  // Number of blocks encrypted side by side
  ParallelBlocks = 4;
  StateSize = ParallelBlocks*AESBlockSize;
  RoundConstants: array[0..9] of Byte = ($01,$02,$04,$08,$10,$20,$40,$80,$1B,$36);

type
  TAESState = array[0..StateSize-1] of Byte;
  TBitPlanes = TAESBitPlanes;

var
  HardwareAvailable: Boolean;
  // Inverse of the AES S-box
  InvSBox: array[0..255] of Byte;


function AESHardwareAvailable: Boolean;

begin
  Result:=HardwareAvailable;
end;


// Detect AES-NI (ECX bit 25), SSSE3 (bit 9) and PCLMULQDQ (bit 1) in CPUID leaf 1
procedure DetectHardware;

{$IFDEF AESNI}
const
  Needed = (1 shl 25) or (1 shl 9) or (1 shl 1);
{$ENDIF}

begin
{$IFDEF AESNI}
  HardwareAvailable:=(CPUID(1).ecx and Needed)=Needed;
{$ELSE}
  HardwareAvailable:=False;
{$ENDIF}
end;


// Transpose the 8x8 bit matrix in aValue, where bit 8*R+C is row R, column C
procedure Transpose8x8(var aValue: QWord);

var
  lT: QWord;

begin
  lT:=(aValue xor (aValue shr 7)) and QWord($00AA00AA00AA00AA);
  aValue:=aValue xor lT xor (lT shl 7);
  lT:=(aValue xor (aValue shr 14)) and QWord($0000CCCC0000CCCC);
  aValue:=aValue xor lT xor (lT shl 14);
  lT:=(aValue xor (aValue shr 28)) and QWord($00000000F0F0F0F0);
  aValue:=aValue xor lT xor (lT shl 28);
end;


// AES S-box on the bit planes aQ, as a circuit of logic gates (Boyar-Peralta)
procedure SBoxCircuit(var aQ: TBitPlanes);

var
  x0, x1, x2, x3, x4, x5, x6, x7: QWord;
  y1, y2, y3, y4, y5, y6, y7, y8, y9, y10, y11, y12, y13, y14, y15, y16, y17, y18, y19, y20, y21: QWord;
  z0, z1, z2, z3, z4, z5, z6, z7, z8, z9, z10, z11, z12, z13, z14, z15, z16, z17: QWord;
  t0, t1, t2, t3, t4, t5, t6, t7, t8, t9, t10, t11, t12, t13, t14, t15, t16, t17, t18, t19: QWord;
  t20, t21, t22, t23, t24, t25, t26, t27, t28, t29, t30, t31, t32, t33, t34, t35, t36, t37, t38, t39: QWord;
  t40, t41, t42, t43, t44, t45, t46, t47, t48, t49, t50, t51, t52, t53, t54, t55, t56, t57, t58, t59: QWord;
  t60, t61, t62, t63, t64, t65, t66, t67: QWord;
  s0, s1, s2, s3, s4, s5, s6, s7: QWord;

begin
  x0:=aQ[7];
  x1:=aQ[6];
  x2:=aQ[5];
  x3:=aQ[4];
  x4:=aQ[3];
  x5:=aQ[2];
  x6:=aQ[1];
  x7:=aQ[0];
  // Top linear transformation
  y14:=x3 xor x5;
  y13:=x0 xor x6;
  y9:=x0 xor x3;
  y8:=x0 xor x5;
  t0:=x1 xor x2;
  y1:=t0 xor x7;
  y4:=y1 xor x3;
  y12:=y13 xor y14;
  y2:=y1 xor x0;
  y5:=y1 xor x6;
  y3:=y5 xor y8;
  t1:=x4 xor y12;
  y15:=t1 xor x5;
  y20:=t1 xor x1;
  y6:=y15 xor x7;
  y10:=y15 xor t0;
  y11:=y20 xor y9;
  y7:=x7 xor y11;
  y17:=y10 xor y11;
  y19:=y10 xor y8;
  y16:=t0 xor y11;
  y21:=y13 xor y16;
  y18:=x0 xor y16;
  // Non-linear section
  t2:=y12 and y15;
  t3:=y3 and y6;
  t4:=t3 xor t2;
  t5:=y4 and x7;
  t6:=t5 xor t2;
  t7:=y13 and y16;
  t8:=y5 and y1;
  t9:=t8 xor t7;
  t10:=y2 and y7;
  t11:=t10 xor t7;
  t12:=y9 and y11;
  t13:=y14 and y17;
  t14:=t13 xor t12;
  t15:=y8 and y10;
  t16:=t15 xor t12;
  t17:=t4 xor t14;
  t18:=t6 xor t16;
  t19:=t9 xor t14;
  t20:=t11 xor t16;
  t21:=t17 xor y20;
  t22:=t18 xor y19;
  t23:=t19 xor y21;
  t24:=t20 xor y18;
  t25:=t21 xor t22;
  t26:=t21 and t23;
  t27:=t24 xor t26;
  t28:=t25 and t27;
  t29:=t28 xor t22;
  t30:=t23 xor t24;
  t31:=t22 xor t26;
  t32:=t31 and t30;
  t33:=t32 xor t24;
  t34:=t23 xor t33;
  t35:=t27 xor t33;
  t36:=t24 and t35;
  t37:=t36 xor t34;
  t38:=t27 xor t36;
  t39:=t29 and t38;
  t40:=t25 xor t39;
  t41:=t40 xor t37;
  t42:=t29 xor t33;
  t43:=t29 xor t40;
  t44:=t33 xor t37;
  t45:=t42 xor t41;
  z0:=t44 and y15;
  z1:=t37 and y6;
  z2:=t33 and x7;
  z3:=t43 and y16;
  z4:=t40 and y1;
  z5:=t29 and y7;
  z6:=t42 and y11;
  z7:=t45 and y17;
  z8:=t41 and y10;
  z9:=t44 and y12;
  z10:=t37 and y3;
  z11:=t33 and y4;
  z12:=t43 and y13;
  z13:=t40 and y5;
  z14:=t29 and y2;
  z15:=t42 and y9;
  z16:=t45 and y14;
  z17:=t41 and y8;
  // Bottom linear transformation
  t46:=z15 xor z16;
  t47:=z10 xor z11;
  t48:=z5 xor z13;
  t49:=z9 xor z10;
  t50:=z2 xor z12;
  t51:=z2 xor z5;
  t52:=z7 xor z8;
  t53:=z0 xor z3;
  t54:=z6 xor z7;
  t55:=z16 xor z17;
  t56:=z12 xor t48;
  t57:=t50 xor t53;
  t58:=z4 xor t46;
  t59:=z3 xor t54;
  t60:=t46 xor t57;
  t61:=z14 xor t57;
  t62:=t52 xor t58;
  t63:=t49 xor t58;
  t64:=z4 xor t59;
  t65:=t61 xor t62;
  t66:=z1 xor t63;
  s0:=t59 xor t63;
  s6:=t56 xor not t62;
  s7:=t48 xor not t60;
  t67:=t64 xor t65;
  s3:=t53 xor t66;
  s4:=t51 xor t66;
  s5:=t47 xor t65;
  s1:=t64 xor not s3;
  s2:=t55 xor not t67;
  aQ[7]:=s0;
  aQ[6]:=s1;
  aQ[5]:=s2;
  aQ[4]:=s3;
  aQ[3]:=s4;
  aQ[2]:=s5;
  aQ[1]:=s6;
  aQ[0]:=s7;
end;


// Bit planes of the 64 bytes of aState: bit J of plane I is bit I of byte J
procedure ToPlanes(const aState: TAESState; out aPlanes: TBitPlanes);

var
  G, I, K: Integer;
  lValue: QWord;

begin
  FillChar(aPlanes,SizeOf(aPlanes),0);
  for G:=0 to 7 do
    begin
    lValue:=0;
    for K:=0 to 7 do
      lValue:=lValue or (QWord(aState[8*G+K]) shl (8*K));
    Transpose8x8(lValue);
    for I:=0 to 7 do
      aPlanes[I]:=aPlanes[I] or (((lValue shr (8*I)) and $FF) shl (8*G));
    end;
end;


// The 64 bytes whose bit planes are aPlanes
procedure FromPlanes(const aPlanes: TBitPlanes; out aState: TAESState);

var
  G, I, K: Integer;
  lValue: QWord;

begin
  for G:=0 to 7 do
    begin
    lValue:=0;
    for I:=0 to 7 do
      lValue:=lValue or (((aPlanes[I] shr (8*G)) and $FF) shl (8*I));
    Transpose8x8(lValue);
    for K:=0 to 7 do
      aState[8*G+K]:=Byte(lValue shr (8*K));
    end;
end;


// Replace every byte of aState by its S-box value
procedure SubBytes(var aState: TAESState);

var
  lPlanes: TBitPlanes;

begin
  ToPlanes(aState,lPlanes);
  SBoxCircuit(lPlanes);
  FromPlanes(lPlanes,aState);
  FillChar(lPlanes,SizeOf(lPlanes),0);
end;


// Rotate row R of every block left by R positions; byte R+4*C of block B is bit 16*B+R+4*C
procedure ShiftRows(var aQ: TBitPlanes);

var
  I: Integer;
  lX: QWord;

begin
  for I:=0 to 7 do
    begin
    lX:=aQ[I];
    aQ[I]:=(lX and QWord($1111111111111111))
      or ((lX shr 4) and QWord($0222022202220222)) or ((lX shl 12) and QWord($2000200020002000))
      or ((lX shr 8) and QWord($0044004400440044)) or ((lX shl 8) and QWord($4400440044004400))
      or ((lX shr 12) and QWord($0008000800080008)) or ((lX shl 4) and QWord($8880888088808880));
    end;
end;


// Plane aX with every byte replaced by the byte one row further down the same column
function NextRow(aX: QWord): QWord; inline;

begin
  Result:=((aX shr 1) and QWord($7777777777777777)) or ((aX shl 3) and QWord($8888888888888888));
end;


// Plane aX with every byte replaced by the byte two rows further down the same column
function NextRow2(aX: QWord): QWord; inline;

begin
  Result:=((aX shr 2) and QWord($3333333333333333)) or ((aX shl 2) and QWord($CCCCCCCCCCCCCCCC));
end;


// Multiply every column of every block by the MixColumns matrix
procedure MixColumns(var aQ: TBitPlanes);

var
  I: Integer;
  lSum, lRest: TBitPlanes;
  lRow1: QWord;

begin
  for I:=0 to 7 do
    begin
    lRow1:=NextRow(aQ[I]);
    lSum[I]:=aQ[I] xor lRow1;
    lRest[I]:=lRow1 xor NextRow2(aQ[I]) xor NextRow(NextRow2(aQ[I]));
    end;
  aQ[0]:=lSum[7] xor lRest[0];
  aQ[1]:=lSum[0] xor lSum[7] xor lRest[1];
  aQ[2]:=lSum[1] xor lRest[2];
  aQ[3]:=lSum[2] xor lSum[7] xor lRest[3];
  aQ[4]:=lSum[3] xor lSum[7] xor lRest[4];
  aQ[5]:=lSum[4] xor lRest[5];
  aQ[6]:=lSum[5] xor lRest[6];
  aQ[7]:=lSum[6] xor lRest[7];
end;


// XOR the round key planes aKey into aQ
procedure AddRoundKey(var aQ: TBitPlanes; const aKey: TBitPlanes); inline;

var
  I: Integer;

begin
  for I:=0 to 7 do
    aQ[I]:=aQ[I] xor aKey[I];
end;


procedure TAES.Init(aKey: PByte; aKeyLen: SizeInt);

var
  B, I, J, lNk: Integer;
  lKeys: array[0..15*AESBlockSize-1] of Byte;
  lTemp: TAESState;
  lFirst: Byte;

begin
  case aKeyLen of
    16: FRounds:=10;
    24: FRounds:=12;
    32: FRounds:=14;
  else
    FRounds:=0;
    Raise EAES.CreateFmt(SErrKeySize,[aKeyLen]);
  end;
  FillChar(lKeys,SizeOf(lKeys),0);
  Move(aKey^,lKeys,aKeyLen);
  lNk:=aKeyLen div 4;
  FillChar(lTemp,SizeOf(lTemp),0);
  for I:=lNk to 4*(FRounds+1)-1 do
    begin
    Move(lKeys[4*(I-1)],lTemp,4);
    if (I mod lNk)=0 then
      begin
      lFirst:=lTemp[0];
      lTemp[0]:=lTemp[1];
      lTemp[1]:=lTemp[2];
      lTemp[2]:=lTemp[3];
      lTemp[3]:=lFirst;
      SubBytes(lTemp);
      lTemp[0]:=lTemp[0] xor RoundConstants[(I div lNk)-1];
      end
    else if (lNk>6) and ((I mod lNk)=4) then
      SubBytes(lTemp);
    for J:=0 to 3 do
      lKeys[4*I+J]:=lKeys[4*(I-lNk)+J] xor lTemp[J];
    end;
  FillChar(FRoundKeys,SizeOf(FRoundKeys),0);
  FillChar(FKeys,SizeOf(FKeys),0);
  FHardware:=AESUseHardware and HardwareAvailable;
  Move(lKeys,FKeys,(FRounds+1)*AESBlockSize);
  if not FHardware then
    for I:=0 to FRounds do
      begin
      for B:=0 to ParallelBlocks-1 do
        Move(lKeys[I*AESBlockSize],lTemp[B*AESBlockSize],AESBlockSize);
      ToPlanes(lTemp,FRoundKeys[I]);
      end;
  FillChar(lKeys,SizeOf(lKeys),0);
  FillChar(lTemp,SizeOf(lTemp),0);
end;


procedure TAES.Init(const aKey: TBytes);

begin
  Init(PByte(aKey),Length(aKey));
end;


procedure TAES.EncryptBlocks(aIn, aOut: PByte; aCount: SizeInt);

var
  R, lCount: Integer;
  lState: TAESState;
  lQ: TBitPlanes;
{$IFDEF AESNI}
  lJob: TAESNIJob;
{$ENDIF}

begin
  if aCount<0 then
    Raise EAES.CreateFmt(SErrBlockCount,[aCount]);
  if FRounds=0 then
    Raise EAES.Create(SErrNotInitialized);
{$IFDEF AESNI}
  if FHardware then
    begin
    lJob:=Default(TAESNIJob);
    lJob.Keys:=@FKeys;
    lJob.Rounds:=FRounds;
    lJob.Src:=aIn;
    lJob.Dst:=aOut;
    lJob.Blocks:=aCount;
    AESNIEncryptBlocks(lJob);
    Exit;
    end;
{$ENDIF}
  while aCount>0 do
    begin
    if aCount>ParallelBlocks then
      lCount:=ParallelBlocks
    else
      lCount:=aCount;
    FillChar(lState,SizeOf(lState),0);
    Move(aIn^,lState,lCount*AESBlockSize);
    ToPlanes(lState,lQ);
    AddRoundKey(lQ,FRoundKeys[0]);
    for R:=1 to FRounds-1 do
      begin
      SBoxCircuit(lQ);
      ShiftRows(lQ);
      MixColumns(lQ);
      AddRoundKey(lQ,FRoundKeys[R]);
      end;
    SBoxCircuit(lQ);
    ShiftRows(lQ);
    AddRoundKey(lQ,FRoundKeys[FRounds]);
    FromPlanes(lQ,lState);
    Move(lState,aOut^,lCount*AESBlockSize);
    Inc(aIn,lCount*AESBlockSize);
    Inc(aOut,lCount*AESBlockSize);
    Dec(aCount,lCount);
    end;
  FillChar(lState,SizeOf(lState),0);
  FillChar(lQ,SizeOf(lQ),0);
end;


procedure TAES.EncryptBlock(const aIn: TAESBlock; out aOut: TAESBlock);

begin
  EncryptBlocks(@aIn,@aOut,1);
end;


{$push}{$R-}{$Q-}
procedure TAES.EncryptCounter(var aCounter: TAESBlock; aIn, aOut: PByte; aCount: SizeInt);

var
  B, I, lBlocks: Integer;
  lCounter: DWord;
  lStream: TAESState;
{$IFDEF AESNI}
  lJob: TAESNIJob;
{$ENDIF}

begin
  if aCount<0 then
    Raise EAES.CreateFmt(SErrBlockCount,[aCount]);
  if FRounds=0 then
    Raise EAES.Create(SErrNotInitialized);
{$IFDEF AESNI}
  if FHardware then
    begin
    lJob:=Default(TAESNIJob);
    lJob.Keys:=@FKeys;
    lJob.Rounds:=FRounds;
    lJob.Counter:=@aCounter;
    lJob.Src:=aIn;
    lJob.Dst:=aOut;
    lJob.Blocks:=aCount;
    AESNICounterBlocks(lJob);
    Exit;
    end;
{$ENDIF}
  lCounter:=(DWord(aCounter[12]) shl 24) or (DWord(aCounter[13]) shl 16) or (DWord(aCounter[14]) shl 8) or aCounter[15];
  while aCount>0 do
    begin
    if aCount>ParallelBlocks then
      lBlocks:=ParallelBlocks
    else
      lBlocks:=aCount;
    for B:=0 to lBlocks-1 do
      begin
      Move(aCounter,lStream[B*AESBlockSize],12);
      lStream[B*AESBlockSize+12]:=Byte(lCounter shr 24);
      lStream[B*AESBlockSize+13]:=Byte(lCounter shr 16);
      lStream[B*AESBlockSize+14]:=Byte(lCounter shr 8);
      lStream[B*AESBlockSize+15]:=Byte(lCounter);
      Inc(lCounter);
      end;
    EncryptBlocks(@lStream,@lStream,lBlocks);
    for I:=0 to lBlocks*AESBlockSize-1 do
      aOut[I]:=aIn[I] xor lStream[I];
    Inc(aIn,lBlocks*AESBlockSize);
    Inc(aOut,lBlocks*AESBlockSize);
    Dec(aCount,lBlocks);
    end;
  aCounter[12]:=Byte(lCounter shr 24);
  aCounter[13]:=Byte(lCounter shr 16);
  aCounter[14]:=Byte(lCounter shr 8);
  aCounter[15]:=Byte(lCounter);
  FillChar(lStream,SizeOf(lStream),0);
end;
{$pop}


{$push}{$R-}{$Q-}
// Fill InvSBox from the S-box circuit
procedure InitInvSBox;

var
  I, J: Integer;
  lState: TAESState;

begin
  for I:=0 to 3 do
    begin
    for J:=0 to StateSize-1 do
      lState[J]:=I*StateSize+J;
    SubBytes(lState);
    for J:=0 to StateSize-1 do
      InvSBox[lState[J]]:=I*StateSize+J;
    end;
end;


// InvSBox[aX], reading every entry of the table
function InvSub(aX: Byte): Byte;

var
  I: Integer;
  lDiff, lMask: DWord;

begin
  Result:=0;
  for I:=0 to 255 do
    begin
    lDiff:=DWord(I xor aX)-DWord(1);
    lMask:=DWord(0)-((lDiff shr 31) and 1);
    Result:=Result or (InvSBox[I] and Byte(lMask));
    end;
end;


// aX times 2 in GF(2^8)
function XTime(aX: Byte): Byte; inline;

begin
  Result:=Byte((aX shl 1) xor ($1B and (0-(aX shr 7))));
end;


// aX times aY in GF(2^8), without branching on aX
function GMul(aX, aY: Byte): Byte;

var
  I: Integer;

begin
  Result:=0;
  for I:=0 to 7 do
    begin
    Result:=Result xor (aX and Byte(0-((aY shr I) and 1)));
    aX:=XTime(aX);
    end;
end;


procedure TAES.DecryptBlocks(aIn, aOut: PByte; aCount: SizeInt);

var
  B, C, I, R: Integer;
  lState, lTemp: TAESBlock;

begin
  if aCount<0 then
    Raise EAES.CreateFmt(SErrBlockCount,[aCount]);
  if FRounds=0 then
    Raise EAES.Create(SErrNotInitialized);
  for B:=0 to aCount-1 do
    begin
    Move(aIn^,lState,AESBlockSize);
    for I:=0 to AESBlockSize-1 do
      lState[I]:=lState[I] xor FKeys[FRounds*AESBlockSize+I];
    for R:=FRounds-1 downto 0 do
      begin
      // InvShiftRows and InvSubBytes
      for C:=0 to 3 do
        for I:=0 to 3 do
          lTemp[I+4*((C+I) and 3)]:=InvSub(lState[I+4*C]);
      for I:=0 to AESBlockSize-1 do
        lState[I]:=lTemp[I] xor FKeys[R*AESBlockSize+I];
      if R>0 then
        for C:=0 to 3 do
          begin
          lTemp[0]:=lState[4*C];
          lTemp[1]:=lState[4*C+1];
          lTemp[2]:=lState[4*C+2];
          lTemp[3]:=lState[4*C+3];
          lState[4*C]:=GMul(lTemp[0],14) xor GMul(lTemp[1],11) xor GMul(lTemp[2],13) xor GMul(lTemp[3],9);
          lState[4*C+1]:=GMul(lTemp[0],9) xor GMul(lTemp[1],14) xor GMul(lTemp[2],11) xor GMul(lTemp[3],13);
          lState[4*C+2]:=GMul(lTemp[0],13) xor GMul(lTemp[1],9) xor GMul(lTemp[2],14) xor GMul(lTemp[3],11);
          lState[4*C+3]:=GMul(lTemp[0],11) xor GMul(lTemp[1],13) xor GMul(lTemp[2],9) xor GMul(lTemp[3],14);
          end;
      end;
    Move(lState,aOut^,AESBlockSize);
    Inc(aIn,AESBlockSize);
    Inc(aOut,AESBlockSize);
    end;
  FillChar(lState,SizeOf(lState),0);
  FillChar(lTemp,SizeOf(lTemp),0);
end;
{$pop}


procedure TAES.DecryptCBC(const aIV: TAESBlock; aIn, aOut: PByte; aLen: SizeInt);

var
  I: Integer;
  lPrevious, lCipher: TAESBlock;

begin
  if (aLen<0) or ((aLen mod AESBlockSize)<>0) then
    Raise EAES.CreateFmt(SErrCBCLength,[aLen]);
  lPrevious:=aIV;
  while aLen>0 do
    begin
    Move(aIn^,lCipher,AESBlockSize);
    DecryptBlocks(@lCipher,aOut,1);
    for I:=0 to AESBlockSize-1 do
      aOut[I]:=aOut[I] xor lPrevious[I];
    lPrevious:=lCipher;
    Inc(aIn,AESBlockSize);
    Inc(aOut,AESBlockSize);
    Dec(aLen,AESBlockSize);
    end;
  FillChar(lPrevious,SizeOf(lPrevious),0);
end;


procedure TAES.Clear;

begin
  FillChar(FRoundKeys,SizeOf(FRoundKeys),0);
  FillChar(FKeys,SizeOf(FKeys),0);
  FRounds:=0;
  FHardware:=False;
end;


initialization
  DetectHardware;
  InitInvSBox;
end.
