{ The fixed Huffman tables of inflate: setting them up allocates nothing, and blocks with fixed
  codes decode right. The test writes its own streams from the fixed codes of RFC 1951 section
  3.2.6: every literal, every length and distance code at both ends of its range, and each
  reserved code, which must be refused. CheckTablesAllocateNothing runs first, because tables
  built at run time allocate only on their first use. }
program tinflatefixed;

{$mode objfpc}{$H+}

uses
  SysUtils, zbase, inftrees, zinflate;

const
  { RFC 1951 section 3.2.5: the length codes' base lengths and extra bits }
  cLenBase: array[257..285] of Word = (3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31,
    35, 43, 51, 59, 67, 83, 99, 115, 131, 163, 195, 227, 258);
  cLenExtra: array[257..285] of Byte = (0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2,
    3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0);
  { and the distance codes' base distances and extra bits }
  cDistBase: array[0..29] of Word = (1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193,
    257, 385, 513, 769, 1025, 1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577);
  cDistExtra: array[0..29] of Byte = (0, 0, 0, 0, 1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6,
    7, 7, 8, 8, 9, 9, 10, 10, 11, 11, 12, 12, 13, 13);

var
  gPrev: TMemoryManager;
  gAllocs: LongInt = 0;
  gErrors: LongInt = 0;
  { the stream being written }
  gData: array of Byte;
  gCount: LongInt;
  gBits: Cardinal;
  gNBits: LongInt;
  { what it must inflate to, and the inflated output }
  gOut: array of Byte;
  gOutLen: LongInt;
  gDec: array of Byte;

function CountingGetMem(Size: PtrUInt): Pointer;
begin
  Inc(gAllocs);
  Result := gPrev.GetMem(Size);
end;

function CountingAllocMem(Size: PtrUInt): Pointer;
begin
  Inc(gAllocs);
  Result := gPrev.AllocMem(Size);
end;

procedure CheckTablesAllocateNothing;
var
  lMM: TMemoryManager;
  lZ: z_stream;
  lBl, lBd: cardinal;
  lTl, lTd: pInflate_huft;
  lRes: integer;
begin
  FillChar(lZ, SizeOf(lZ), 0);
  lMM := gPrev;
  lMM.GetMem := @CountingGetMem;
  lMM.AllocMem := @CountingAllocMem;
  gAllocs := 0;
  SetMemoryManager(lMM);
  try
    lRes := inflate_trees_fixed(lBl, lBd, lTl, lTd, lZ);
  finally
    SetMemoryManager(gPrev);
  end;
  if gAllocs <> 0 then
    begin
      writeln('setting up the fixed tables made ', gAllocs, ' allocation(s)');
      Inc(gErrors);
    end;
  if (lRes <> Z_OK) or (lBl <> 9) or (lBd <> 5) or (lTl = nil) or (lTd = nil) then
    begin
      writeln('fixed tables: result ', lRes, ', depths ', lBl, ' / ', lBd);
      Inc(gErrors);
    end;
end;

procedure PutByte(aValue: Byte);
begin
  if gCount = Length(gData) then
    SetLength(gData, Length(gData) * 2 + 1024);
  gData[gCount] := aValue;
  Inc(gCount);
end;

{ aCount bits of aValue, the least significant first (RFC 1951 section 3.1.1) }
procedure PutBits(aValue: Cardinal; aCount: LongInt);
begin
  while aCount > 0 do
    begin
      gBits := gBits or ((aValue and 1) shl gNBits);
      aValue := aValue shr 1;
      Dec(aCount);
      Inc(gNBits);
      if gNBits = 8 then
        begin
          PutByte(Byte(gBits));
          gBits := 0;
          gNBits := 0;
        end;
    end;
end;

{ a Huffman code of aLen bits, the most significant first }
procedure PutCode(aCode: Cardinal; aLen: LongInt);
begin
  while aLen > 0 do
    begin
      Dec(aLen);
      PutBits((aCode shr aLen) and 1, 1);
    end;
end;

{ the fixed code of literal / length symbol aSym }
procedure PutLitLen(aSym: LongInt);
begin
  if aSym <= 143 then
    PutCode($30 + aSym, 8)
  else if aSym <= 255 then
    PutCode($190 + aSym - 144, 9)
  else if aSym <= 279 then
    PutCode(aSym - 256, 7)
  else
    PutCode($C0 + aSym - 280, 8);
end;

procedure AddOut(aValue: Byte);
begin
  if gOutLen = Length(gOut) then
    SetLength(gOut, Length(gOut) * 2 + 1024);
  gOut[gOutLen] := aValue;
  Inc(gOutLen);
end;

procedure PutLiteral(aValue: Byte);
begin
  PutLitLen(aValue);
  AddOut(aValue);
end;

{ aLength bytes from aDist back, written with length code aSym and distance code aDSym }
procedure PutMatch(aSym, aLength, aDSym, aDist: LongInt);
var
  i: LongInt;
begin
  PutLitLen(aSym);
  PutBits(aLength - cLenBase[aSym], cLenExtra[aSym]);
  PutCode(aDSym, 5);
  PutBits(aDist - cDistBase[aDSym], cDistExtra[aDSym]);
  for i := 1 to aLength do
    AddOut(gOut[gOutLen - aDist]);
end;

{ a zlib header and the start of a last block with fixed codes }
procedure StartStream;
begin
  gCount := 0;
  gBits := 0;
  gNBits := 0;
  gOutLen := 0;
  PutByte($78);
  PutByte($01);
  PutBits(1, 1);
  PutBits(1, 2);
end;

{ the end of the block, then the Adler-32 checksum of the output }
procedure EndStream;
var
  a, b: Cardinal;
  i: LongInt;
begin
  PutLitLen(256);
  if gNBits > 0 then
    PutBits(0, 8 - gNBits);
  a := 1;
  b := 0;
  for i := 0 to gOutLen - 1 do
    begin
      a := (a + gOut[i]) mod 65521;
      b := (b + a) mod 65521;
    end;
  PutByte(b shr 8);
  PutByte(b and $FF);
  PutByte(a shr 8);
  PutByte(a and $FF);
end;

{ inflates the stream into gDec, whole or one input byte at a time }
function RunInflate(aByteWise: Boolean; out aTotal: LongInt; out aMsg: string): LongInt;
var
  lZ: z_stream;
begin
  aTotal := 0;
  aMsg := '';
  FillChar(lZ, SizeOf(lZ), 0);
  Result := inflateInit(lZ);
  if Result <> Z_OK then
    Exit;
  try
    lZ.next_out := @gDec[0];
    lZ.avail_out := Length(gDec);
    if aByteWise then
      repeat
        if lZ.total_in >= gCount then
          Break;
        lZ.next_in := @gData[LongInt(lZ.total_in)];
        lZ.avail_in := 1;
        Result := inflate(lZ, Z_NO_FLUSH);
      until Result <> Z_OK
    else
      begin
        lZ.next_in := @gData[0];
        lZ.avail_in := gCount;
        Result := inflate(lZ, Z_FINISH);
      end;
    aTotal := lZ.total_out;
    aMsg := lZ.msg;
  finally
    inflateEnd(lZ);
  end;
end;

const
  cHow: array[Boolean] of string = ('whole', 'one byte at a time');

procedure CheckValid(const aWhat: string);
var
  lRes, lTotal: LongInt;
  lMsg: string;
  lByteWise: Boolean;
begin
  for lByteWise := False to True do
    begin
      FillChar(gDec[0], Length(gDec), 0);
      lRes := RunInflate(lByteWise, lTotal, lMsg);
      if (lRes <> Z_STREAM_END) or (lTotal <> gOutLen) or not CompareMem(@gDec[0], @gOut[0], gOutLen) then
        begin
          writeln(aWhat, ', ', cHow[lByteWise], ': result ', lRes, ' "', lMsg, '", ', lTotal, ' of ', gOutLen, ' bytes');
          Inc(gErrors);
        end;
    end;
end;

{ the reserved code must be refused as such: a stream decoded past it fails later anyway, at
  its checksum }
procedure CheckRefused(const aWhat, aMsg: string);
var
  lRes, lTotal: LongInt;
  lMsg: string;
  lByteWise: Boolean;
begin
  { more input than the decoder needs to reach the reserved code }
  if gNBits > 0 then
    PutBits(0, 8 - gNBits);
  PutBits(0, 64);
  for lByteWise := False to True do
    begin
      lRes := RunInflate(lByteWise, lTotal, lMsg);
      if (lRes <> Z_DATA_ERROR) or (lMsg <> aMsg) then
        begin
          writeln(aWhat, ', ', cHow[lByteWise], ': result ', lRes, ' "', lMsg, '", expected Z_DATA_ERROR "', aMsg, '"');
          Inc(gErrors);
        end;
    end;
end;

function MaxLength(aSym: LongInt): LongInt;
begin
  Result := cLenBase[aSym] + (1 shl cLenExtra[aSym]) - 1;
  { code 284's range ends at 257; 258 has a code of its own }
  if aSym = 284 then
    Result := 257;
end;

var
  lSym, lDSym, lValue: LongInt;
begin
  GetMemoryManager(gPrev);
  CheckTablesAllocateNothing;
  SetLength(gDec, 40000);

  { every literal; every length code at the bottom and the top of its range; every distance
    code at the bottom and the top of its range, behind 32768 bytes of history }
  StartStream;
  for lValue := 0 to 255 do
    PutLiteral(lValue);
  for lSym := 257 to 285 do
    begin
      PutMatch(lSym, cLenBase[lSym], 0, 1);
      if MaxLength(lSym) <> cLenBase[lSym] then
        PutMatch(lSym, MaxLength(lSym), 0, 1);
    end;
  lValue := 0;
  while gOutLen < 32768 + 16 do
    begin
      PutLiteral(Byte(lValue * 7 + lValue shr 8));
      Inc(lValue);
    end;
  for lDSym := 0 to 29 do
    begin
      PutMatch(257, 3, lDSym, cDistBase[lDSym]);
      if cDistExtra[lDSym] > 0 then
        PutMatch(257, 3, lDSym, cDistBase[lDSym] + (1 shl cDistExtra[lDSym]) - 1);
    end;
  EndStream;
  CheckValid('every code');

  { the reserved codes: literal / length 286 and 287, distance 30 and 31 }
  for lSym := 286 to 287 do
    begin
      StartStream;
      PutLiteral(65);
      PutLitLen(lSym);
      CheckRefused('literal / length code ' + IntToStr(lSym), 'invalid literal/length code');
    end;
  for lDSym := 30 to 31 do
    begin
      StartStream;
      PutLiteral(65);
      PutLitLen(257);
      PutCode(lDSym, 5);
      CheckRefused('distance code ' + IntToStr(lDSym), 'invalid distance code');
    end;

  if gErrors <> 0 then
    Halt(1);
  writeln('ok');
end.
