{ %cpu=aarch64 }
{ instructions of ARMv8.0 to ARMv8.8 in the aarch64 assembler reader }
program ta64asmins1;

const
  { the names of an instruction come before those of the program }
  c = 1;
  c7 = 2;

{$ASMCPU ANY}
procedure Code; assembler; nostackframe;
asm
.Lback:
  // base
  udf #1
  bfc x0, #4, #8
  cinc x0, x1, ne
  casp w8, w9, w4, w5, [x1]
  ldtrsw x4, [x1, #16]
  ic ivau, x0
  sys #3, C7, C14, #1, x0
  bti c
  psb csync
  xpaclri
  // 8.1 to 8.8
  crc32cx w0, w1, x2
  sqrdmlah v0.4s, v1.4s, v2.4s
  stllr x4, [x1]
  esb
  paciza x0
  ldraa x4, [x1, #16]!
  retaa
  fjcvtzs w0, d1
  fcmla v0.4s, v1.4s, v2.4s, #90
  fcadd v0.4h, v1.4h, v2.4h, #270
  ldaprb w4, [x1]
  stlur x4, [x1, #16]
  rmif x1, #1, #4
  cfinv
  frint64x v0.4s, v1.4s
  sb
  irg x0, x1, x2
  stg x4, [x1], #16
  ldgm x4, [x1]
  subps x0, x1, x2
  usdot v0.4s, v1.16b, v2.4b[1]
  smmla v0.4s, v1.16b, v2.16b
  wfet x1
  bc.eq .Lback
  cpyfp [x0]!, [x8]!, x1!
  setgp [x0]!, x1!, x8
  // crypto and half precision
  eor3 v0.16b, v1.16b, v2.16b, v3.16b
  bcax v0.16b, v1.16b, v2.16b, v3.16b
  xar v0.2d, v1.2d, v2.2d, #23
  rax1 v0.2d, v1.2d, v2.2d
  sm3tt1a v0.4s, v1.4s, v2.s[1]
  sm4e v0.4s, v1.4s
  fmlal v0.2s, v1.2h, v2.2h
  fmlsl2 v0.4s, v1.4h, v2.h[3]
  bfdot v0.4s, v1.8h, v2.2h[1]
  bfcvtn2 v0.8h, v1.4s
end;

const
  Expected: array[0..45] of LongWord = (
    $00000001,$B37C1FE0,$9A810420,$08287C24,$B8810824,$D50B7520,$D50B7E20,$D503245F,
    $D503223F,$D50320FF,$9AC25C20,$6E828420,$C89F7C24,$D503221F,$DAC123E0,$F8202C24,
    $D65F0BFF,$1E7E0020,$6E82CC20,$2E42F420,$38BFC024,$D9010024,$BA008424,$D500401F,
    $6E21F820,$D50330FF,$9AC21020,$D9201424,$D9E00024,$BAC20020,$4FA2F020,$4E82A420,
    $D5031001,$54FFFBF0,$19080420,$1DC80420,$CE020C20,$CE220C20,$CE825C20,$CE628C20,
    $CE429020,$CEC08420,$0E22EC20,$6FB2C020,$4F62F020,$4EA16820);

var
  I: LongInt;
  Bad: Boolean;
begin
  Bad:=False;
  for I:=Low(Expected) to High(Expected) do
    if PLongWord(@Code)[I]<>Expected[I] then
      begin
        WriteLn('instruction ',I,': ',HexStr(PLongWord(@Code)[I],8),', expected ',HexStr(Expected[I],8));
        Bad:=True;
      end;
  if Bad then
    Halt(1);
  WriteLn('ok');
end.
