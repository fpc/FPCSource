{ %cpu=aarch64 }
{ The inline assembler accepts a destination and sources of different
  arrangements in the narrowing, widening, long and wide instructions, and their
  mnemonics; the external assembler checks every arrangement it gets }
program ta64neonarr1;

type
  TQuad = packed array[0..3] of longword;
  TPair = packed array[0..1] of qword;

procedure Forms; assembler; nostackframe;
asm
  xtn v0.8b, v1.8h
  xtn2 v0.16b, v1.8h
  sqxtn v0.4h, v1.4s
  sqxtn2 v0.8h, v1.4s
  sqxtun v0.2s, v1.2d
  sqxtun2 v0.4s, v1.2d
  uqxtn v0.8b, v1.8h
  uqxtn2 v0.16b, v1.8h
  shrn v0.8b, v1.8h, #3
  shrn2 v0.16b, v1.8h, #3
  rshrn v0.4h, v1.4s, #5
  rshrn2 v0.8h, v1.4s, #5
  sqshrn v0.2s, v1.2d, #7
  sqshrn2 v0.4s, v1.2d, #7
  sqrshrn v0.8b, v1.8h, #1
  sqrshrn2 v0.16b, v1.8h, #1
  sqshrun v0.4h, v1.4s, #2
  sqshrun2 v0.8h, v1.4s, #2
  sqrshrun v0.2s, v1.2d, #3
  sqrshrun2 v0.4s, v1.2d, #3
  uqshrn v0.8b, v1.8h, #4
  uqshrn2 v0.16b, v1.8h, #4
  uqrshrn v0.4h, v1.4s, #4
  uqrshrn2 v0.8h, v1.4s, #4
  addhn v0.8b, v1.8h, v2.8h
  addhn2 v0.16b, v1.8h, v2.8h
  raddhn v0.4h, v1.4s, v2.4s
  raddhn2 v0.8h, v1.4s, v2.4s
  subhn v0.2s, v1.2d, v2.2d
  subhn2 v0.4s, v1.2d, v2.2d
  rsubhn v0.8b, v1.8h, v2.8h
  rsubhn2 v0.16b, v1.8h, v2.8h
  fcvtn v0.2s, v1.2d
  fcvtn2 v0.4s, v1.2d
  fcvtxn v0.2s, v1.2d
  fcvtxn2 v0.4s, v1.2d
  fcvtl v0.2d, v1.2s
  fcvtl2 v0.2d, v1.4s
  saddl v0.8h, v1.8b, v2.8b
  saddl2 v0.8h, v1.16b, v2.16b
  uaddl v0.4s, v1.4h, v2.4h
  uaddl2 v0.4s, v1.8h, v2.8h
  ssubl v0.2d, v1.2s, v2.2s
  ssubl2 v0.2d, v1.4s, v2.4s
  usubl v0.8h, v1.8b, v2.8b
  usubl2 v0.8h, v1.16b, v2.16b
  sabal v0.8h, v1.8b, v2.8b
  sabal2 v0.8h, v1.16b, v2.16b
  uabal v0.4s, v1.4h, v2.4h
  uabal2 v0.4s, v1.8h, v2.8h
  sabdl v0.2d, v1.2s, v2.2s
  sabdl2 v0.2d, v1.4s, v2.4s
  uabdl v0.8h, v1.8b, v2.8b
  uabdl2 v0.8h, v1.16b, v2.16b
  smull v0.8h, v1.8b, v2.8b
  smull2 v0.8h, v1.16b, v2.16b
  umull v0.2d, v1.2s, v2.2s
  umull2 v0.2d, v1.4s, v2.4s
  smlal v0.4s, v1.4h, v2.4h
  smlal2 v0.4s, v1.8h, v2.8h
  umlal v0.2d, v1.2s, v2.2s
  umlal2 v0.2d, v1.4s, v2.4s
  smlsl v0.8h, v1.8b, v2.8b
  smlsl2 v0.8h, v1.16b, v2.16b
  umlsl v0.4s, v1.4h, v2.4h
  umlsl2 v0.4s, v1.8h, v2.8h
  sqdmull v0.4s, v1.4h, v2.4h
  sqdmull2 v0.4s, v1.8h, v2.8h
  sqdmlal v0.2d, v1.2s, v2.2s
  sqdmlal2 v0.2d, v1.4s, v2.4s
  sqdmlsl v0.4s, v1.4h, v2.4h
  sqdmlsl2 v0.4s, v1.8h, v2.8h
  pmull v0.8h, v1.8b, v2.8b
  pmull2 v0.8h, v1.16b, v2.16b
  sshll v0.8h, v1.8b, #2
  sshll2 v0.8h, v1.16b, #2
  ushll v0.4s, v1.4h, #3
  ushll2 v0.4s, v1.8h, #3
  shll v0.8h, v1.8b, #8
  shll2 v0.8h, v1.16b, #8
  sxtl v0.2d, v1.2s
  sxtl2 v0.2d, v1.4s
  uxtl v0.8h, v1.8b
  uxtl2 v0.8h, v1.16b
  saddw v0.8h, v1.8h, v2.8b
  saddw2 v0.8h, v1.8h, v2.16b
  uaddw v0.4s, v1.4s, v2.4h
  uaddw2 v0.4s, v1.4s, v2.8h
  ssubw v0.2d, v1.2d, v2.2s
  ssubw2 v0.2d, v1.2d, v2.4s
  usubw v0.8h, v1.8h, v2.8b
  usubw2 v0.8h, v1.8h, v2.16b
  saddlp v0.4h, v1.8b
  uaddlp v0.2s, v1.4h
  sadalp v0.1d, v1.2s
  uadalp v0.8h, v1.16b
  facge v0.4s, v1.4s, v2.4s
  fmaxnmv s0, v1.4s
  smaxv b0, v1.16b
  srhadd v0.8b, v1.8b, v2.8b
  suqadd v0.4s, v1.4s
  sabd v0.4s, v1.4s, v2.4s
  shrn v0.8b, v1.8h, #8
  shrn v0.4h, v1.4s, #16
  shrn v0.2s, v1.2d, #32
  shrn v0.2s, v1.2d, #1
  tbl v0.8b, {v1.16b}, v2.8b
  tbx v0.8b, {v1.16b, v2.16b}, v3.8b
  fmla v0.4s, v1.4s, v2.s[1]
  umull v0.2d, v1.2s, v2.s[0]
  umull2 v0.2d, v1.4s, v2.s[3]
  sqxtn b0, h1
  faddp s0, v1.2s
  faddp v0.4s, v1.4s, v2.4s
  ld1.4s {v0, v1}, [x0]
  ld1.4s {v0.4s}, [x0]
  ld1r.4s {v0}, [x0]
  st1.4s {v0, v1}, [x0]
  ld1 {v0.16b-v3.16b}, [x0]
  ld1 {v0.4s, v1.4s-v3.4s}, [x0]
  ld1 {v0.4s-v1.4s, v2.4s-v3.4s}, [x0]
  ld1 {v0.16b-v0.16b}, [x0]
  ld1 {v31.16b, v0.16b}, [x0]
  ld1 {v0.s}[1], [x0]
  tbl v0.8b, {v1.16b, v2}, v3.8b
  tbl v0.8b, {v1.16b-v2.16b}, v3.8b
  tbl v0.8b, {v1.16b, v2.16b, v3.16b}, v4.8b
  tbl v0.16b, {v1.16b, v2.16b, v3.16b, v4.16b}, v5.16b
  add v0.8h, v1, v2
end;

{ dst := a + b, four 32-bit lanes; v0 and v1 are named without an arrangement }
procedure AddBare(a, b, dst: pointer); assembler; nostackframe;
asm
  ldr q0, [x0]
  ldr q1, [x1]
  add v2.4s, v0, v1
  str q2, [x2]
end;

{ dst[0..1] := the low words of a; dst[2..3] := the low words of b }
procedure Narrow(a, b, dst: pointer); assembler; nostackframe;
asm
  ldr q0, [x0]
  ldr q1, [x1]
  xtn v2.2s, v0.2d
  xtn2 v2.4s, v1.2d
  str q2, [x2]
end;

{ dst := a[0]*b[0], a[1]*b[1], each 64 bits }
procedure MulLow(a, b, dst: pointer); assembler; nostackframe;
asm
  ldr q0, [x0]
  ldr q1, [x1]
  umull v2.2d, v0.2s, v1.2s
  str q2, [x2]
end;

{ dst := 2 * (a[2]*b[2], a[3]*b[3]), each 64 bits }
procedure MulHighTwice(a, b, dst: pointer); assembler; nostackframe;
asm
  ldr q0, [x0]
  ldr q1, [x1]
  umull2 v2.2d, v0.4s, v1.4s
  umlal2 v2.2d, v0.4s, v1.4s
  str q2, [x2]
end;

var
  a, b: TQuad;
  pa, pb, r: TPair;
  q: TQuad;
  failed: boolean;

procedure check(ok: boolean; const what: string);
begin
  if not ok then
    begin
      writeln('wrong: ', what);
      failed:=true;
    end;
end;

begin
  failed:=false;
  pa[0]:=$1111111122222222; pa[1]:=$3333333344444444;
  pb[0]:=$5555555566666666; pb[1]:=$7777777788888888;
  Narrow(@pa,@pb,@q);
  check((q[0]=$22222222) and (q[1]=$44444444) and (q[2]=$66666666) and (q[3]=$88888888), 'xtn / xtn2');
  a[0]:=$FFFFFFFF; a[1]:=3; a[2]:=$80000000; a[3]:=12345;
  b[0]:=$FFFFFFFF; b[1]:=5; b[2]:=4; b[3]:=67890;
  MulLow(@a,@b,@r);
  check((r[0]=qword($FFFFFFFE00000001)) and (r[1]=15), 'umull');
  MulHighTwice(@a,@b,@r);
  check((r[0]=qword($400000000)) and (r[1]=2*qword(12345)*67890), 'umull2 / umlal2');
  AddBare(@a,@b,@q);
  check((q[0]=$FFFFFFFE) and (q[1]=8) and (q[2]=$80000004) and (q[3]=12345+67890), 'add with bare registers');
  if failed then
    halt(1);
  writeln('ok');
end.
