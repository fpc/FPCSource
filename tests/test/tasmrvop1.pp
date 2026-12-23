{ %cpu=riscv64 }
{ %skiptarget=android }
{ uses absolute addresses, which position independent programs cannot have }
{ operands of the RISC-V inline assembler: register, rounding mode and CSR
  names, addresses with an offset, constants }
program tasmrvop1;

const
  Four = 4;
  { the number of fcsr: a constant of the program comes before a name }
  frm = 3;

type
  TRec = record
    a, b, fa0: longint;
  end;

var
  Data: array[0..3] of longint = (11,22,33,44);
  Rec: TRec = (a: 400; b: 500; fa0: 600);
  Bad: boolean = false;

procedure Check(const what: shortstring; value, expected: longint);
begin
  if value<>expected then
    begin
      WriteLn(what,': ',value,' instead of ',expected);
      Bad:=true;
    end;
end;


{ the ABI names of the floating point registers }
function Average(a, b: single): longint; assembler; nostackframe;
asm
  fmv.w.x ft11, zero
  fadd.s fa0, fa0, ft11
  fadd.s ft0, fa0, fa1
  fmv.s fa7, ft0
  fcvt.w.s a0, fa7, rtz
end;


{ names of the program that are the assembler's as well }
function Names(fa1, ft2: longint): longint;
var
  res, rtz: longint;
  fs1: TRec;
begin
  rtz:=1000;
  fs1.fa0:=100;
  asm
    lw a0, fa1
    lw a1, ft2
    add a0, a0, a1
    lw a1, fs1.fa0
    add a0, a0, a1
    lw a1, rtz
    add a0, a0, a1
    sw a0, res
  end ['a0','a1','ft0','fs11'];
  Names:=res;
end;


type
  TModes = array[0..5] of longint;

procedure Convert(x: single; var res: TModes); assembler; nostackframe;
asm
  fcvt.w.s t0, fa0, rne
  sw t0, 0(a0)
  fcvt.w.s t0, fa0, rtz
  sw t0, Four(a0)
  fcvt.w.s t0, fa0, rdn
  sw t0, Four+4(a0)
  fcvt.w.s t0, fa0, RUP
  sw t0, 12(a0)
  fcvt.w.s t0, fa0, rmm
  sw t0, 4*4(a0)
  { towards minus infinity }
  csrrwi t1, 2, 2
  fcvt.w.s t0, fa0, dyn
  sw t0, 20(a0)
  fsrm t1
end;

procedure CheckModes(x: single; rne, rtz, rdn, rup, rmm: longint);
var
  res: TModes;
begin
  Convert(x,res);
  Check('rne',res[0],rne);
  Check('rtz',res[1],rtz);
  Check('rdn',res[2],rdn);
  Check('rup',res[3],rup);
  Check('rmm',res[4],rmm);
  Check('dyn',res[5],rdn);
end;

{ 1/3 rounded up less 1/3 rounded down, as integers, and the same of 1/3*1/3+1/3 }
function Third: longint; assembler; nostackframe;
asm
  li t0, 1
  li t1, 3
  fcvt.s.w ft0, t0, rne
  fcvt.s.w ft1, t1
  fdiv.s ft2, ft0, ft1, rup
  fdiv.s ft3, ft0, ft1, rdn
  fmv.x.w a0, ft2
  fmv.x.w a1, ft3
  sub a0, a0, a1
  fmadd.s ft4, ft3, ft3, ft3, rup
  fmadd.s ft5, ft3, ft3, ft3, rdn
  fmv.x.w a1, ft4
  fmv.x.w a2, ft5
  sub a1, a1, a2
  slli a1, a1, 4
  or a0, a0, a1
end;


{ writes and reads the flags and the whole register }
function Flags: longint; assembler; nostackframe;
asm
  csrr t2, fcsr
  csrwi fflags, 0
  csrsi fflags, 5
  csrrci t0, fflags, 1
  csrr t1, fflags
  { this is fcsr, whose number the constant has }
  csrr a0, frm
  andi a0, a0, 31
  slli t0, t0, 8
  or a0, a0, t0
  slli t1, t1, 16
  or a0, a0, t1
  csrw fcsr, t2
end;


function LabelOffset: longint; assembler; nostackframe;
asm
.Lhere:
  la a0, .Lhere+Four
  la a1, .Lhere-4
  sub a0, a0, a1
  la a1, .Lhere
  la a2, LabelOffset
  sub a1, a1, a2
  or a0, a0, a1
  la a1, LabelOffset+4
  sub a1, a1, a2
  slli a1, a1, 8
  or a0, a0, a1
end;

function JumpOffset: longint; assembler; nostackframe;
asm
  li a0, 0
  j .Lskip+4
.Lskip:
  .long 0
  addi a0, a0, 1
end;

function GlobalOffset: longint; assembler; nostackframe;
asm
  la a0, Data+8
  lw a0, -Four(a0)
  la a1, Data-Four
  lw a1, 16(a1)
  add a0, a0, a1
  lui a1, %hi(Data+8)
  lw a1, %lo(Data+8)(a1)
  add a0, a0, a1
  lui a1, %hi(Rec.fa0-4)
  lw a1, %lo(Rec.fa0-4)(a1)
  add a0, a0, a1
.Lgot:
  auipc a1, %got_pcrel_hi(Data)
  ld a1, %pcrel_lo(.Lgot)(a1)
  lw a1, 0(a1)
  add a0, a0, a1
  addi a1, a1, %lo(0)
  la a2, Data+2048
  lw a1, -2048(a2)
  add a0, a0, a1
  la a2, Data-2047
  lw a1, 2047(a2)
  add a0, a0, a1
  la a2, (Data-Four+8)
  lw a1, 0(a2)
  add a0, a0, a1
end;

function Address: longint; assembler; nostackframe;
asm
  lui a0, %hi(0x12345fff)
  addi a0, a0, %lo(0x12345fff)
end;

function Constants: longint; assembler; nostackframe;
asm
  li a0, 'A'
  li a1, (Four+1)
  add a0, a0, a1
  addi a0, a0, sizeof TRec
end;


{ registers of the machine mode, and those a routine must preserve: assembled, not executed }
procedure Code; assembler; nostackframe;
asm
  csrr a0, mstatus
  csrrw zero, MTVEC, a0
  csrsi mie, 8
  csrr a0, TRec.b
  fmv.s fs0, fs11
end;

const
  Words: array[0..4] of longword = ($30002573,$30551073,$30446073,$00402573,$21bd8453);
var
  i: longint;
  w: longword;
begin
  Check('Average',Average(3.5,4.25),7);
  Check('Names',Names(1,20),1121);
  CheckModes(2.5,2,2,2,3,3);
  CheckModes(-2.5,-2,-2,-3,-2,-3);
  Check('Third',Third,1+1 shl 4);
  Check('Flags',Flags,4+5 shl 8+4 shl 16);
  Check('LabelOffset',LabelOffset,8+4 shl 8);
  Check('JumpOffset',JumpOffset,1);
  Check('GlobalOffset',GlobalOffset,22+44+33+500+11+11+11+22);
  Check('Address',Address,$12345fff);
  Check('Constants',Constants,65+5+12);
  for i:=low(Words) to high(Words) do
    begin
      Move((pbyte(@Code)+i*4)^,w,4);
      Check('word',longint(w),longint(Words[i]));
    end;
  if Bad then
    Halt(1);
  WriteLn('ok');
end.
