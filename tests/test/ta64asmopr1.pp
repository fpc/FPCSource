{ %cpu=aarch64 }
{ operands the aarch64 assembler reader takes: the words must be those of GNU as }
program ta64asmopr1;

const
  nshst = 1;
  fpcr = 1;
  eight = 8;

procedure Code; assembler; nostackframe;
asm
  // named operands: barriers, prefetch and system operations, system registers
  dmb ish
  dmb OSHLD
  dsb sy
  isb sy
  dmb #11
  // a constant of the program comes before a name, where a number can stand
  dmb nshst
  prfm pldl1keep, [x0, #64]
  prfm pstl2strm, [x0, w1, sxtw #3]
  prfm #5, [x0, x1, lsl #3]
  dc cvau, x0
  dc zva, x3
  tlbi vmalle1
  at s1e1r, x0
  mrs x0, ctr_el0
  mrs x1, S3_3_C13_C0_2
  mrs x2, fpcr
  msr tpidr_el0, x2
  msr daifset, #2
  // floating point constants
  fmov d0, #1.0
  fmov s31, #-0.125
  fmov s30, #- 0.125
  fmov v0.4s, #2.5e0
  fmov v0.2d, #1.25e+1
  fmov s0, #5e-1
  fmov d0, #-nshst+2
  fcmp d0, #0.0
  fcmpe s1, #0.0
  fcmgt v0.4s, v1.4s, #0.0
  // shifted vector immediates, shifts by zero
  movi v0.4s, #1, lsl #24
  movi v0.2s, #1, msl #16
  mvni v31.8h, #255, lsl #8
  orr v3.4s, #128, lsl #16
  bic v3.8h, #128
  add x0, x1, x2, lsr #0
  add x0, x1, x2, lsl #63
  add w0, w1, #16, lsl #0
  // b and h registers, index registers of every access size
  ldr b1, [x2, #4095]
  str h1, [x2], #-1
  ldr h1, [x2, #8190]
  ldr h1, [x2, w3, uxtw #1]
  str h1, [x2, x3]
  strb w4, [x1, w2, uxtw]
  ldrh w7, [x0, x5, lsl #1]
  ldrsh x0, [x1, w2, sxtw #1]
  ldrsw x0, [x1, x2, lsl #2]
  ldr w0, [x1, w2, uxtw]
  ldr x0, [x1, x2, sxtx #3]
  ldr q2, [x10, x8, lsl #4]
  ldpsw x0, x1, [x2, #4]
  // an offset of zero that writes back
  ldr x0, [x1], #0
  ldr x0, [x1, #0]!
  // a label with an offset, a constant of the program as offset
.Lhere:
  adr x0, .Lhere+8
  ldr x1, .Lhere-4
  ldr x0, [x1, eight]
  str x0, [x1], eight+8
  // references of other instructions
  ldtr x0, [x1, #-256]
  sttrh w0, [x1, #255]
  // conditions, arrangements, register sets
  fcsel d0, d1, d2, ne
  faddp d0, v1.2d
  tbl v0.16b, {v31.16b, v0.16b}, v2.16b
  tbl v0.16b, {v30.16b-v1.16b}, v2.16b
  ld1 {v0.16b, v1.16b-v3.16b}, [x0], #64
end;

const
  Expected: array[0..61] of LongWord = (
    $D5033BBF,$D50331BF,$D5033F9F,$D5033FDF,$D5033BBF,$D50331BF,$F9802000,$F8A1D813,
    $F8A17805,$D50B7B20,$D50B7423,$D508871F,$D5087800,$D53B0020,$D53BD041,$D53B4402,
    $D51BD042,$D50342DF,$1E6E1000,$1E38101F,$1E38101E,$4F00F480,$6F01F520,$1E2C1000,$1E6E1000,
    $1E602008,$1E202038,$4EA0C820,$4F006420,$0F00D420,$6F07A7FF,$4F045403,$6F049403,
    $8B420020,$8B02FC20,$11004020,$3D7FFC41,$7C1FF441,$7D7FFC41,$7C635841,$7C236841,
    $38224824,$78657807,$78A2D820,$B8A27820,$B8624820,$F862F820,$3CE87942,$69408440,
    $F8400420,$F8400C20,$10000040,$58FFFFC1,$F9400420,$F8010420,$F8500820,$780FF820,
    $1E621C20,$7E70D820,$4E0223E0,$4E0263C0,$4CDF2000);

{ the same operands in a routine with a frame, locals and other code }
function NotZero(aValue: Double): Boolean;
var
  lRes: LongWord;
begin
  lRes:=5;
  asm
    dmb ish
    prfm pldl1keep, [sp, #0]
    ldr d0, aValue
    mrs x2, fpcr
    fcmp d0, #0.0
    cset w0, ne
    str w0, lRes
    msr fpcr, x2
  end;
  NotZero:=lRes=1;
end;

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
  if NotZero(0.0) or not NotZero(0.5) then
    begin
      WriteLn('routine with a frame');
      Bad:=True;
    end;
  if Bad then
    Halt(1);
  WriteLn('ok');
end.
