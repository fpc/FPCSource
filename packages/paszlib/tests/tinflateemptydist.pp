{ Dynamic blocks and their distance codes, as RFC 1951 and zlib take them: a block with no distance
  codes inflates while it uses none, and a distance code read in it is an invalid distance code; one
  distance code of one bit works, and the code it leaves undefined is invalid; an oversubscribed or
  incomplete set of distance codes is refused as such. The test writes its own streams, from RFC 1951
  section 3.2.7, and inflates each with all its input at once, which lets inflate_fast run, and one
  input byte at a time. }
program tinflateemptydist;

{$mode objfpc}{$H+}

uses
  SysUtils, zbase, zinflate;

const
  { the order of the code length code's lengths in a block header }
  cClOrder: array[0..18] of Byte = (16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15);
  cHow: array[Boolean] of string = ('all input at once', 'one byte at a time');

var
  gErrors: LongInt = 0;
  { the stream being written }
  gData: array of Byte;
  gCount: LongInt;
  gBits: Cardinal;
  gNBits: LongInt;
  { what it must inflate to }
  gOut: array of Byte;
  gOutLen: LongInt;
  gDec: array of Byte;
  { the code length code and the literal / length code of the block being written }
  gClLens: array[0..18] of Byte;
  gClCodes: array[0..18] of Cardinal;
  gLitLens: array[0..257] of Byte;
  gLitCodes: array[0..257] of Cardinal;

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

{ RFC 1951 section 3.2.2: the codes of a set of code lengths }
procedure MakeCodes(const aLens: array of Byte; var aCodes: array of Cardinal);
var
  lCount: array[0..15] of LongInt;
  lNext: array[0..15] of Cardinal;
  lCode: Cardinal;
  i: LongInt;
begin
  FillChar(lCount, SizeOf(lCount), 0);
  for i := 0 to High(aLens) do
    if aLens[i] > 0 then
      Inc(lCount[aLens[i]]);
  lCode := 0;
  for i := 1 to 15 do
    begin
      lCode := (lCode + Cardinal(lCount[i - 1])) shl 1;
      lNext[i] := lCode;
    end;
  for i := 0 to High(aLens) do
    if aLens[i] > 0 then
      begin
        aCodes[i] := lNext[aLens[i]];
        Inc(lNext[aLens[i]]);
      end;
end;

procedure PutCl(aSym: LongInt);
begin
  PutCode(gClCodes[aSym], gClLens[aSym]);
end;

{ aCount zero lengths, through code length code 18 (11 to 138 each) or 0 }
procedure PutZeros(aCount: LongInt);
var
  n: LongInt;
begin
  while aCount > 0 do
    begin
      n := aCount;
      if n > 138 then
        n := 138;
      if n < 11 then
        begin
          PutCl(0);
          Dec(aCount);
        end
      else
        begin
          PutCl(18);
          PutBits(n - 11, 7);
          Dec(aCount, n);
        end;
    end;
end;

procedure AddOut(aValue: Byte);
begin
  if gOutLen = Length(gOut) then
    SetLength(gOut, Length(gOut) * 2 + 1024);
  gOut[gOutLen] := aValue;
  Inc(gOutLen);
end;

{ a zlib header }
procedure StartStream;
begin
  gCount := 0;
  gBits := 0;
  gNBits := 0;
  gOutLen := 0;
  PutByte($78);
  PutByte($01);
end;

{ the header of a dynamic block. Its literal / length code: 'a' (97) of one bit, and either
  (aWithLength) the end of block (256) and length code 257 (a length of 3) of two bits each, or the
  end of block alone, of one bit. Its distance codes have the lengths aDistLens (each 0, 1 or 2). }
procedure StartBlock(aLast, aWithLength: Boolean; const aDistLens: array of Byte);
var
  i, lLast: LongInt;
begin
  PutBits(Ord(aLast), 1);
  PutBits(2, 2);
  if aWithLength then
    PutBits(258 - 257, 5)
  else
    PutBits(257 - 257, 5);
  PutBits(Length(aDistLens) - 1, 5);
  FillChar(gClLens, SizeOf(gClLens), 0);
  gClLens[0] := 2;
  gClLens[1] := 2;
  gClLens[2] := 2;
  gClLens[18] := 2;
  MakeCodes(gClLens, gClCodes);
  lLast := 0;
  for i := 0 to 18 do
    if gClLens[cClOrder[i]] > 0 then
      lLast := i;
  PutBits(lLast + 1 - 4, 4);
  for i := 0 to lLast do
    PutBits(gClLens[cClOrder[i]], 3);
  FillChar(gLitLens, SizeOf(gLitLens), 0);
  gLitLens[97] := 1;
  if aWithLength then
    begin
      gLitLens[256] := 2;
      gLitLens[257] := 2;
    end
  else
    gLitLens[256] := 1;
  MakeCodes(gLitLens, gLitCodes);
  PutZeros(97);
  PutCl(1);
  PutZeros(158);
  if aWithLength then
    begin
      PutCl(2);
      PutCl(2);
    end
  else
    PutCl(1);
  for i := 0 to High(aDistLens) do
    PutCl(aDistLens[i]);
end;

procedure PutLit(aSym: LongInt);
begin
  PutCode(gLitCodes[aSym], gLitLens[aSym]);
end;

procedure PutAs(aCount: LongInt);
begin
  while aCount > 0 do
    begin
      PutLit(97);
      AddOut(97);
      Dec(aCount);
    end;
end;

{ length code 257 (3 bytes) at distance 1, its distance code written as the bit aDistBit }
procedure PutMatch(aDistBit: Cardinal);
begin
  PutLit(257);
  PutBits(aDistBit, 1);
  AddOut(97);
  AddOut(97);
  AddOut(97);
end;

{ the end of the block, then the Adler-32 checksum of the output }
procedure EndStream;
var
  a, b: Cardinal;
  i: LongInt;
begin
  PutLit(256);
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

{ inflates gData[aFrom .. aFrom + aCount - 1] with lZ, all at once or one byte at a time }
function InflateInto(var aZ: z_stream; aFrom, aCount: LongInt; aByteWise: Boolean): LongInt;
begin
  aZ.next_out := @gDec[0];
  aZ.avail_out := Length(gDec);
  if aByteWise then
    begin
      Result := Z_OK;
      while (Result = Z_OK) and (aCount > 0) do
        begin
          aZ.next_in := @gData[aFrom];
          aZ.avail_in := 1;
          Result := inflate(aZ, Z_NO_FLUSH);
          Inc(aFrom);
          Dec(aCount);
        end;
    end
  else
    begin
      aZ.next_in := @gData[aFrom];
      aZ.avail_in := aCount;
      Result := inflate(aZ, Z_FINISH);
    end;
end;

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
    Result := InflateInto(lZ, 0, gCount, aByteWise);
    aTotal := lZ.total_out;
    aMsg := lZ.msg;
  finally
    inflateEnd(lZ);
  end;
end;

procedure CheckInflates(const aWhat: string);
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

procedure CheckRefused(const aWhat, aMsg: string);
var
  lRes, lTotal: LongInt;
  lMsg: string;
  lByteWise: Boolean;
begin
  { more input than the decoder needs to reach the refusal, and enough for inflate_fast }
  if gNBits > 0 then
    PutBits(0, 8 - gNBits);
  PutBits(0, 512);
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

{ one z_stream inflates a stream with no distance codes, then, after inflateReset, one with a
  distance code }
procedure CheckReset;
var
  lFirst: array of Byte;
  lFirstOut, lSecondOut: LongInt;
  lZ: z_stream;
  lRes: LongInt;
begin
  StartStream;
  StartBlock(True, True, [0]);
  PutAs(200);
  EndStream;
  SetLength(lFirst, gCount);
  Move(gData[0], lFirst[0], gCount);
  lFirstOut := gOutLen;
  StartStream;
  StartBlock(True, True, [1]);
  PutAs(200);
  PutMatch(0);
  EndStream;
  lSecondOut := gOutLen;
  FillChar(lZ, SizeOf(lZ), 0);
  if inflateInit(lZ) <> Z_OK then
    begin
      writeln('inflateInit failed');
      Inc(gErrors);
      Exit;
    end;
  try
    lZ.next_out := @gDec[0];
    lZ.avail_out := Length(gDec);
    lZ.next_in := @lFirst[0];
    lZ.avail_in := Length(lFirst);
    lRes := inflate(lZ, Z_FINISH);
    if (lRes <> Z_STREAM_END) or (lZ.total_out <> lFirstOut) then
      begin
        writeln('before inflateReset: result ', lRes, ' "', lZ.msg, '", ', lZ.total_out, ' of ', lFirstOut, ' bytes');
        Inc(gErrors);
      end;
    inflateReset(lZ);
    lRes := InflateInto(lZ, 0, gCount, False);
    if (lRes <> Z_STREAM_END) or (lZ.total_out <> lSecondOut) or not CompareMem(@gDec[0], @gOut[0], lSecondOut) then
      begin
        writeln('after inflateReset: result ', lRes, ' "', lZ.msg, '", ', lZ.total_out, ' of ', lSecondOut, ' bytes');
        Inc(gErrors);
      end;
  finally
    inflateEnd(lZ);
  end;
end;

var
  lBit: Cardinal;
begin
  SetLength(gDec, 4096);

  StartStream;
  StartBlock(True, True, [0]);
  PutAs(200);
  EndStream;
  CheckInflates('no distance codes, literals only');

  StartStream;
  StartBlock(True, True, [0, 0]);
  PutAs(200);
  EndStream;
  CheckInflates('two distance codes of length zero, literals only');

  StartStream;
  StartBlock(True, False, [0]);
  PutAs(200);
  EndStream;
  CheckInflates('no length codes, no distance codes');

  for lBit := 0 to 1 do
    begin
      StartStream;
      StartBlock(True, True, [0]);
      PutAs(1);
      PutMatch(lBit);
      CheckRefused('no distance codes, a length code used, distance bit ' + IntToStr(lBit), 'invalid distance code');
    end;

  StartStream;
  StartBlock(True, True, [1]);
  PutAs(200);
  PutMatch(0);
  EndStream;
  CheckInflates('one distance code, used');

  StartStream;
  StartBlock(True, True, [1]);
  PutAs(1);
  PutMatch(1);
  CheckRefused('one distance code, the undefined one used', 'invalid distance code');

  StartStream;
  StartBlock(False, False, [0]);
  PutAs(200);
  PutLit(256);
  StartBlock(True, True, [1]);
  PutAs(100);
  PutMatch(0);
  EndStream;
  CheckInflates('a block with no distance codes, then a block with one');

  CheckReset;

{$ifndef PKZIP_BUG_WORKAROUND}
  { (with PKZIP_BUG_WORKAROUND an incomplete set is taken, and an oversubscribed one is not refused) }
  StartStream;
  StartBlock(True, True, [1, 1, 1]);
  CheckRefused('three distance codes of one bit', 'oversubscribed distance tree');

  StartStream;
  StartBlock(True, True, [1, 2]);
  CheckRefused('distance codes of one and two bits', 'incomplete distance tree');
{$endif}

  if gErrors <> 0 then
    Halt(1);
  writeln('ok');
end.
