{ %CPU=x86_64 }
{ %TARGET=win64 }
{ Delphi's Win64 assembler pseudo-ops .PUSHNV, .SAVENV, .PARAMS and .NOFRAME:
  stack parameters and locals by name, the probes of a large allocation,
  whether there is a frame, the alignment of RSP in the body, the registers
  they save, and an exception unwinding through such a routine, also after
  its body moved RSP. }
program tasmpseudo;

{$mode delphi}
{$asmmode intel}

uses
  sysutils;

type
  TRegs = record
    rbx, rsi, r12, xmm6lo, xmm6hi, xmm9lo, xmm9hi: Int64;
  end;
  PRegs = ^TRegs;

  TVictimRaised = class
  end;

  { a constructor written in assembler, around which the compiler adds calls
    of its own }
  TFrameObj = class
    procedure AfterConstruction; override;
    constructor Create;
  end;

  { and a destructor }
  TFrameObj2 = class
    procedure BeforeDestruction; override;
    destructor Destroy; override;
  end;

const
  cRbx = $1111111111111111;
  cRsi = $2222222222222222;
  cXmm6 = $3333333333333333;
  cR12 = $4444444444444444;
  cXmm9 = $5555555555555555;
  cXmm6Hi = $6666666666666666;
  cXmm9Hi = $7777777777777777;
  cJunk = $0BAD0BAD0BAD0BAD;

var
  gVictim: procedure;
  gCaught: longint;
  gCaughtClass: string;
  { set just before a victim's own raise or fault: the exception came from
    the body, not from its prologue }
  gReached: longint;
  gProbeShort, gProbeLoop: Int64;

{ ---- stack parameters, read by name ---- }

function PushThree5th(a, b, c, d, e: Int64): Int64;
asm
  .PUSHNV RBX
  .PUSHNV RSI
  .PUSHNV RDI
  mov rax, e
end;

function Params0_5th(a, b, c, d, e: Int64): Int64;
asm
  .PARAMS 0
  mov rax, e
end;

function Params0Mixed5th(a, b, c, d, e: Int64): Int64;
asm
  .PARAMS 0
  .SAVENV XMM6
  .PUSHNV RSI
  mov rax, e
end;

function NoFrame5th(a, b, c, d, e: Int64): Int64;
asm
  .NOFRAME
  mov rax, e
end;

function NoFramePush5th(a, b, c, d, e: Int64): Int64;
asm
  .NOFRAME
  .PUSHNV RBX
  mov rax, e
end;

{ .NOFRAME asks a nostackframe routine for what it has already; such a
  routine names no stack parameter, as before (nothing sets RBP for it) }
function NoStackFrame(a: Int64): Int64; assembler; nostackframe;
asm
  .NOFRAME
  mov rax, rcx
end;

{ called with the caller's RBP in RCX: 1 when RBP is still the caller's and
  RSP is as the call left it (8 mod 16), so nothing was pushed or allocated }
function NoStackFrameRbp(aRbp: Int64): Int64; assembler; nostackframe;
asm
  .NOFRAME
  xor eax, eax
  cmp rbp, rcx
  jne @1
  mov rdx, rsp
  and rdx, 15
  cmp rdx, 8
  jne @1
  mov eax, 1
@1:
end;

function NoFrameLocal5th(a, b, c, d, e: Int64): Int64;
var
  l: Int64;
asm
  .NOFRAME
  mov l, rcx
  mov rax, e
  add rax, l
end;

{ locals, saved registers and an outgoing area of 48 bytes }
function LocalsAndArea(a, b, c, d, e: Int64): Int64;
var
  l1, l2, l3: Int64;
asm
  .PUSHNV RBX
  .SAVENV XMM6
  .PARAMS 6
  mov rbx, rcx
  mov l1, rbx
  mov l2, rdx
  mov l3, r8
  { the whole outgoing area is the routine's to use }
  mov rax, cJunk
  mov [rsp], rax
  mov [rsp + 8], rax
  mov [rsp + 16], rax
  mov [rsp + 24], rax
  mov [rsp + 32], rax
  mov [rsp + 40], rax
  mov rax, l1
  add rax, l2
  add rax, l3
  add rax, e
end;

{ calls LocalsAndArea with known values in both halves of XMM6 }
function CallLocalsAndArea: Int64;
asm
  .SAVENV XMM6
  .PARAMS 5
  mov rax, cXmm6
  movq xmm6, rax
  mov rax, cXmm6Hi
  movq xmm0, rax
  punpcklqdq xmm6, xmm0
  mov ecx, 1
  mov edx, 2
  mov r8d, 3
  mov r9d, 4
  mov qword ptr [rsp + 32], 705
  call LocalsAndArea
end;

{ the pseudo-ops are declarations: their place, case and repetition do not
  matter, a volatile register is ignored, two .PARAMS give the larger, a
  negative one the minimum, and .PARAMS makes a frame despite .NOFRAME }
function MixedDecls5th(a, b, c, d, e: Int64): Int64;
asm
  .params 2
  .NoFrame
  .pushnv rax
  .savenv xmm0
  mov rax, e
  .PushNV rbx
  .PUSHNV RBX
  .PARAMS 6
  .PARAMS -1
end;

{ .PUSHNV RBP with a frame }
function PushRbp5th(a, b, c, d, e: Int64): Int64;
asm
  .PUSHNV RBP
  .PARAMS 4
  mov rax, e
end;

{ a count below 4 still gives the 32-byte area }
function Params2_5th(a, b, c, d, e: Int64): Int64;
asm
  .PARAMS 2
  mov rax, e
end;

{ a negative count on its own: a frame and the 32-byte area }
function NegParams5th(a, b, c, d, e: Int64): Int64;
asm
  .PARAMS -1
  mov rax, e
end;

function LargeLocal(a: Int64): Int64;
var
  l: array[0..999] of Int64;
asm
  .PUSHNV RBX
  mov rbx, rcx
  mov qword ptr l[8 * 999], rbx
  mov qword ptr l[0], 0
  mov rax, qword ptr l[8 * 999]
end;

{ ---- the probes of a large allocation: run in a fresh thread whose large
  requested stack is reserved rather than committed up front, each touches
  its deepest page first, which faults if the pages above it were not
  probed ---- }

{ 16 KB: the per-page probes }
function ProbeShort(a: Int64): Int64;
var
  l: array[0..2047] of Int64;
asm
  .PUSHNV RBX
  mov qword ptr l[0], rcx
  mov qword ptr l[8 * 2047], rcx
  mov rax, qword ptr l[0]
end;

{ 64 KB: the probe loop }
function ProbeLoop(a: Int64): Int64;
var
  l: array[0..8191] of Int64;
asm
  .PUSHNV RBX
  mov qword ptr l[0], rcx
  mov qword ptr l[8 * 8191], rcx
  mov rax, qword ptr l[0]
end;

function ProbeThread(p: Pointer): PtrInt;
begin
  gProbeShort := ProbeShort(31);
  gProbeLoop := ProbeLoop(32);
  Result := 0;
end;

{ ---- whether there is a frame: called with the caller's RBP in RCX, each
  answers 1 when RBP is still the caller's (no frame) ---- }

function CallWithRbp(aFunc: Pointer): Int64;
asm
  .PARAMS 4
  mov rax, rcx
  mov rcx, rbp
  call rax
end;

function FrameNone(aRbp: Int64): Int64;
asm
  .PUSHNV RBX
  xor eax, eax
  cmp rbp, rcx
  jne @1
  mov eax, 1
  jmp @2
@1:
  cmp rbp, rsp
  jne @2
  mov eax, 2
@2:
end;

function FrameNoFrameLocal(aRbp: Int64): Int64;
var
  l: Int64;
asm
  .NOFRAME
  mov l, rcx
  xor eax, eax
  cmp rbp, rcx
  jne @1
  mov eax, 1
  jmp @2
@1:
  cmp rbp, rsp
  jne @2
  mov eax, 2
@2:
end;

{ ---- RSP is 16-byte aligned in the body ---- }

function AlignParams: Int64;
asm
  .PARAMS 4
  mov rax, rsp
  and rax, 15
end;

function AlignPushParams5: Int64;
asm
  .PUSHNV RBX
  .PARAMS 5
  mov rax, rsp
  and rax, 15
end;

function AlignSaveNoFrame: Int64;
asm
  .SAVENV XMM6
  mov rax, rsp
  and rax, 15
end;

{ Delphi 13 leaves RSP 8 bytes off here }
function AlignPushRbpParams: Int64;
asm
  .PUSHNV RBP
  .PARAMS 4
  mov rax, rsp
  and rax, 15
end;

function AlignMixed: Int64;
asm
  .PUSHNV R12
  .SAVENV XMM6
  .SAVENV XMM7
  .PARAMS 2
  mov rax, rsp
  and rax, 15
end;

function AlignNoFrameLocal: Int64;
var
  l: Int64;
asm
  .NOFRAME
  mov l, rax
  mov rax, rsp
  and rax, 15
end;

{ ---- saved registers, with and without an exception ---- }

procedure Raiser;
begin
  gReached := 1;
  raise TVictimRaised.Create;
end;

procedure TryVictim;
begin
  try
    gVictim;
  except
    on E: TObject do
      begin
        Inc(gCaught);
        gCaughtClass := E.ClassName;
      end;
  end;
end;

{ known values in RBX, RSI, R12 and all 128 bits of XMM6 and XMM9 around a
  call of TryVictim }
procedure Harness(aOut: PRegs; aCall: Pointer);
asm
  .PUSHNV RBX
  .PUSHNV RSI
  .PUSHNV RDI
  .PUSHNV R12
  .SAVENV XMM6
  .SAVENV XMM9
  .PARAMS 4
  mov rdi, rcx
  mov [rip + gVictim], rdx
  mov rbx, cRbx
  mov rsi, cRsi
  mov r12, cR12
  mov rax, cXmm6
  movq xmm6, rax
  mov rax, cXmm6Hi
  movq xmm0, rax
  punpcklqdq xmm6, xmm0
  mov rax, cXmm9
  movq xmm9, rax
  mov rax, cXmm9Hi
  movq xmm0, rax
  punpcklqdq xmm9, xmm0
  call TryVictim
  mov [rdi], rbx
  mov [rdi + 8], rsi
  mov [rdi + 16], r12
  movdqu [rdi + 24], xmm6
  movdqu [rdi + 40], xmm9
end;

{ each victim overwrites the registers it declares (an XMM one wholly: movq
  clears the upper half) }
procedure VictimA;
asm
  .PUSHNV RBX
  .PUSHNV RSI
  .SAVENV XMM6
  .PARAMS 4
  mov rbx, cJunk
  mov rsi, cJunk
  movq xmm6, rbx
  call Raiser
end;

{ the call is the last instruction, so the return address starts the
  epilogue, which the unwinder simulates }
procedure VictimB;
asm
  .PUSHNV RBX
  .PARAMS 4
  mov rbx, cJunk
  call Raiser
end;

{ as VictimA, without the exception }
procedure VictimC;
asm
  .PUSHNV RBX
  .PUSHNV RSI
  .SAVENV XMM6
  .PARAMS 4
  mov rbx, cJunk
  mov rsi, cJunk
  movq xmm6, rbx
end;

{ the body moves RSP below its frame before the call }
procedure VictimD;
asm
  .PUSHNV RBX
  .PUSHNV RSI
  .PARAMS 4
  mov rsi, rsp
  sub rsp, 200
  and rsp, -16
  mov rbx, cJunk
  sub rsp, 32
  call Raiser
  add rsp, 32
  mov rsp, rsi
end;

{ locals, a larger outgoing area and other registers }
procedure VictimE;
var
  l: array[0..2] of Int64;
asm
  .PUSHNV R12
  .SAVENV XMM9
  .PARAMS 6
  mov r12, cJunk
  movq xmm9, r12
  mov qword ptr l[0], r12
  mov qword ptr l[16], r12
  mov [rsp + 40], r12
  call Raiser
end;

{ no frame: saved by pushes and an allocation, without the exception }
procedure VictimF;
asm
  .PUSHNV RBX
  .SAVENV XMM6
  mov rbx, cJunk
  movq xmm6, rbx
end;

{ as VictimB, with an instruction after the call: the return address is in
  the body, so the unwinder applies the prologue's codes }
procedure VictimG;
asm
  .PUSHNV RBX
  .PARAMS 4
  mov rbx, cJunk
  call Raiser
  nop
end;

{ no frame, and an exception in the body itself (this victim declares no
  outgoing area, so it makes no call) }
procedure VictimH;
asm
  .PUSHNV RBX
  .SAVENV XMM6
  mov rbx, cJunk
  movq xmm6, rbx
  mov dword ptr [rip + gReached], 1
  xor eax, eax
  mov rax, [rax]
  nop
end;

{ a routine the compiler calls around the constructor uses its home area, as
  any callee may }
procedure TFrameObj.AfterConstruction; assembler; nostackframe;
asm
  mov rax, cJunk
  mov [rsp + 8], rax
  mov [rsp + 16], rax
  mov [rsp + 24], rax
  mov [rsp + 32], rax
end;

{ RCX and RDX are left alone: the code around the body reads them }
constructor TFrameObj.Create; assembler;
asm
  .PUSHNV RBX
  .SAVENV XMM6
  mov rbx, cJunk
  movq xmm6, rbx
  mov rax, rcx
end;

{ the instance is not used: the result of a constructor written in
  assembler is what RAX holds after the code around its body }
procedure VictimObj;
begin
  TFrameObj.Create;
end;

procedure TFrameObj2.BeforeDestruction; assembler; nostackframe;
asm
  mov rax, cJunk
  mov [rsp + 8], rax
  mov [rsp + 16], rax
  mov [rsp + 24], rax
  mov [rsp + 32], rax
end;

destructor TFrameObj2.Destroy; assembler;
asm
  .PUSHNV RBX
  .SAVENV XMM6
  mov rbx, cJunk
  movq xmm6, rbx
end;

procedure VictimObj2;
begin
  TFrameObj2.Create.Free;
end;

{ no frame and a large allocation (probed), unwound from the body }
procedure VictimL;
var
  l: array[0..1023] of Int64;
asm
  .NOFRAME
  .PUSHNV RBX
  .SAVENV XMM6
  mov rbx, cJunk
  movq xmm6, rbx
  mov qword ptr l[0], rbx
  mov dword ptr [rip + gReached], 1
  xor eax, eax
  mov rax, [rax]
  nop
end;

{ a frame, and a body that moves RSP and returns without moving it back: the
  epilogue restores RSP from RBP }
procedure VictimM;
asm
  .PUSHNV RBX
  .SAVENV XMM6
  .PARAMS 4
  sub rsp, 200
  and rsp, -16
  mov rbx, cJunk
  movq xmm6, rbx
end;

{ no frame and nothing allocated: two pushes only }
procedure VictimJ;
asm
  .PUSHNV RBX
  .PUSHNV RSI
  mov rbx, cJunk
  mov rsi, cJunk
  mov dword ptr [rip + gReached], 1
  xor eax, eax
  mov rax, [rax]
  nop
end;

{ the other registers: R13, R14, R15, RDI, RBP (pushed: no frame here),
  XMM7 and XMM15 }
procedure VictimK;
asm
  .PUSHNV R13
  .PUSHNV R14
  .PUSHNV R15
  .PUSHNV RDI
  .PUSHNV RBP
  .SAVENV XMM7
  .SAVENV XMM15
  mov r13, cJunk
  mov r14, cJunk
  mov r15, cJunk
  mov rdi, cJunk
  mov rbp, cJunk
  movq xmm7, r13
  movq xmm15, r13
end;

{ as VictimK, with an exception from the body }
procedure VictimKx;
asm
  .PUSHNV R13
  .PUSHNV R14
  .PUSHNV R15
  .PUSHNV RDI
  .PUSHNV RBP
  .SAVENV XMM7
  .SAVENV XMM15
  mov r13, cJunk
  mov r14, cJunk
  mov r15, cJunk
  mov rdi, cJunk
  mov rbp, cJunk
  movq xmm7, r13
  movq xmm15, r13
  mov dword ptr [rip + gReached], 1
  xor eax, eax
  mov rax, [rax]
  nop
end;

{ 0 when the victim, called through TryVictim, left R13, R14, R15, RDI, RBP
  and all 128 bits of XMM7 and XMM15 as they were }
function HarnessK(aVictim: Pointer): Int64;
asm
  .PUSHNV R12
  .PUSHNV R13
  .PUSHNV R14
  .PUSHNV R15
  .PUSHNV RDI
  .SAVENV XMM7
  .SAVENV XMM15
  .PARAMS 4
  mov [rip + gVictim], rcx
  mov r12, rbp
  mov r13, cRbx
  mov r14, cRsi
  mov r15, cR12
  mov rdi, cXmm9
  mov rax, cXmm6
  movq xmm7, rax
  mov rax, cXmm6Hi
  movq xmm0, rax
  punpcklqdq xmm7, xmm0
  mov rax, cXmm9
  movq xmm15, rax
  mov rax, cXmm9Hi
  movq xmm0, rax
  punpcklqdq xmm15, xmm0
  call TryVictim
  xor eax, eax
  cmp rbp, r12
  jne @bad
  mov r10, cRbx
  cmp r13, r10
  jne @bad
  mov r10, cRsi
  cmp r14, r10
  jne @bad
  mov r10, cR12
  cmp r15, r10
  jne @bad
  mov r10, cXmm9
  cmp rdi, r10
  jne @bad
  movq r11, xmm7
  mov r10, cXmm6
  cmp r11, r10
  jne @bad
  movhlps xmm0, xmm7
  movq r11, xmm0
  mov r10, cXmm6Hi
  cmp r11, r10
  jne @bad
  movq r11, xmm15
  mov r10, cXmm9
  cmp r11, r10
  jne @bad
  movhlps xmm0, xmm15
  movq r11, xmm0
  mov r10, cXmm9Hi
  cmp r11, r10
  jne @bad
  jmp @done
@bad:
  mov eax, 1
@done:
end;

procedure Check(aCode: longint; const aName: string; aGot, aWant: Int64);
begin
  if aGot <> aWant then
    begin
      writeln(aName, ': got ', aGot, ', wanted ', aWant);
      halt(aCode);
    end;
end;

procedure RunVictim(aCode: longint; const aName: string; aVictim: Pointer; const aWantClass: string);
var
  lOut: TRegs;
begin
  FillChar(lOut, SizeOf(lOut), 0);
  gCaught := 0;
  gCaughtClass := '';
  gReached := 0;
  Harness(@lOut, aVictim);
  Check(aCode, aName + ' caught', gCaught, Ord(aWantClass <> ''));
  Check(aCode, aName + ' reached', gReached, Ord(aWantClass <> ''));
  if gCaughtClass <> aWantClass then
    begin
      writeln(aName, ': caught ', gCaughtClass, ', wanted ', aWantClass);
      halt(aCode);
    end;
  Check(aCode, aName + ' rbx', lOut.rbx, cRbx);
  Check(aCode, aName + ' rsi', lOut.rsi, cRsi);
  Check(aCode, aName + ' r12', lOut.r12, cR12);
  Check(aCode, aName + ' xmm6', lOut.xmm6lo, cXmm6);
  Check(aCode, aName + ' xmm6 upper', lOut.xmm6hi, cXmm6Hi);
  Check(aCode, aName + ' xmm9', lOut.xmm9lo, cXmm9);
  Check(aCode, aName + ' xmm9 upper', lOut.xmm9hi, cXmm9Hi);
end;

var
  lThread: TThreadID;
  lHandle: TThreadID;

begin
  Check(1, 'PushThree5th', PushThree5th(1, 2, 3, 4, 105), 105);
  Check(2, 'Params0_5th', Params0_5th(1, 2, 3, 4, 205), 205);
  Check(3, 'Params0Mixed5th', Params0Mixed5th(1, 2, 3, 4, 305), 305);
  Check(4, 'NoFrame5th', NoFrame5th(1, 2, 3, 4, 405), 405);
  Check(5, 'NoFramePush5th', NoFramePush5th(1, 2, 3, 4, 505), 505);
  Check(6, 'NoFrameLocal5th', NoFrameLocal5th(1, 2, 3, 4, 605), 606);
  Check(7, 'LocalsAndArea', CallLocalsAndArea, 711);
  Check(8, 'LargeLocal', LargeLocal(7), 7);
  Check(9, 'NoStackFrame', NoStackFrame(7), 7);
  Check(10, 'AlignParams', AlignParams, 0);
  Check(11, 'AlignPushParams5', AlignPushParams5, 0);
  Check(12, 'AlignSaveNoFrame', AlignSaveNoFrame, 0);
  Check(13, 'AlignPushRbpParams', AlignPushRbpParams, 0);
  Check(14, 'AlignMixed', AlignMixed, 0);
  Check(15, 'AlignNoFrameLocal', AlignNoFrameLocal, 0);
  Check(16, 'MixedDecls5th', MixedDecls5th(1, 2, 3, 4, 805), 805);
  Check(18, 'PushRbp5th', PushRbp5th(1, 2, 3, 4, 905), 905);
  Check(19, 'Params2_5th', Params2_5th(1, 2, 3, 4, 1005), 1005);
  Check(38, 'NegParams5th', NegParams5th(1, 2, 3, 4, 1105), 1105);
  gCaught := 0;
  gReached := 0;
  Check(39, 'VictimK', HarnessK(@VictimK), 0);
  Check(39, 'VictimK caught', gCaught, 0);
  Check(39, 'VictimK reached', gReached, 0);
  gCaught := 0;
  Check(41, 'VictimKx', HarnessK(@VictimKx), 0);
  Check(41, 'VictimKx caught', gCaught, 1);
  Check(41, 'VictimKx reached', gReached, 1);
  Check(30, 'FrameNone', CallWithRbp(@FrameNone), 1);
  Check(31, 'FrameNoFrameLocal', CallWithRbp(@FrameNoFrameLocal), 1);
  Check(44, 'NoStackFrameRbp', CallWithRbp(@NoStackFrameRbp), 1);
  { STACK_SIZE_PARAM_IS_A_RESERVATION: the stack is reserved, and committed
    only as it grows from the top (the probe rows touch far below what the
    thread's start has used) }
  lHandle := BeginThread(nil, 1024 * 1024, @ProbeThread, nil, $10000, lThread);
  WaitForThreadTerminate(lHandle, -1);
  CloseThread(lHandle);
  Check(35, 'ProbeShort', gProbeShort, 31);
  Check(36, 'ProbeLoop', gProbeLoop, 32);
  RunVictim(20, 'VictimC', @VictimC, '');
  RunVictim(21, 'VictimF', @VictimF, '');
  RunVictim(22, 'VictimA', @VictimA, 'TVictimRaised');
  RunVictim(23, 'VictimB', @VictimB, 'TVictimRaised');
  RunVictim(24, 'VictimD', @VictimD, 'TVictimRaised');
  RunVictim(25, 'VictimE', @VictimE, 'TVictimRaised');
  RunVictim(26, 'VictimG', @VictimG, 'TVictimRaised');
  RunVictim(27, 'VictimH', @VictimH, 'EAccessViolation');
  RunVictim(28, 'VictimObj', @VictimObj, '');
  RunVictim(29, 'VictimObj2', @VictimObj2, '');
  RunVictim(40, 'VictimJ', @VictimJ, 'EAccessViolation');
  RunVictim(42, 'VictimL', @VictimL, 'EAccessViolation');
  RunVictim(43, 'VictimM', @VictimM, '');
  writeln('ok');
end.
