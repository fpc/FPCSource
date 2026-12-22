{ %needlibrary }
{ %target=linux }
{ %cpu=i386,x86_64,arm,aarch64,riscv32,riscv64 }
{ %opt=-O- }
{ %delfiles=tlibwalk1a }

{ Calls a library from code that keeps no frame pointer chain: the frame
  pointer register holds a value that is no frame. The backtrace of an
  exception raised in the library must stop at the library's last frame, on
  the thread that loaded the library and on a thread the library has not seen
  before. The library is loaded deep in the stack and called from the top, so
  the bound must still leave the frames above the loading point to the walk }
program tlibwalk1b;

{$mode objfpc}

uses
  cthreads,
  dynlibs;

type
  TRaiseFrameCount = function: longint; cdecl;

const
{$if defined(cpuaarch64)}
  NoFrame = pointer($f302187400000000);
{$elseif defined(cpux86_64)}
  { above every user stack, and not a canonical address with four or five
    level paging }
  NoFrame = pointer($0100000000000000);
{$elseif defined(cpuriscv64)}
  { above every user stack; neither it nor the addresses just below it, which a
    walk reads, are valid with three, four or five level paging }
  NoFrame = pointer($0200000000000000);
{$else}
  { above every user stack, in the page no process has }
  NoFrame = pointer($fffffff0);
{$endif}
  Depth = 32;

var
  gLib: TLibHandle;
  gFunc: TRaiseFrameCount;
  gCount: longint;

{ Calls aFunc with the frame pointer register set to aFrame }
{$if defined(cpuaarch64)}
function CallWithFrame(aFunc, aFrame: pointer): longint; assembler; nostackframe;
asm
  stp x29, x30, [sp, #-16]!
  mov x29, x1
  blr x0
  ldp x29, x30, [sp], #16
end;
{$elseif defined(cputhumb)}
{ Thumb-1 code cannot walk the stack }
function CallWithFrame(aFunc, aFrame: pointer): longint;
begin
  CallWithFrame:=2;
end;
{$elseif defined(cpuarm)}
function CallWithFrame(aFunc, aFrame: pointer): longint; assembler; nostackframe;
asm
  stmfd sp!, {r11, lr}
  mov r11, r1
{$ifdef CPUARM_HAS_BLX}
  blx r0
{$else}
  mov lr, pc
  mov pc, r0
{$endif}
  ldmfd sp!, {r11, pc}
end;
{$elseif defined(cpuriscv64)}
function CallWithFrame(aFunc, aFrame: pointer): longint; assembler; nostackframe;
asm
  addi sp, sp, -16
  sd ra, 8(sp)
  sd s0, 0(sp)
  mv s0, a1
  jalr ra, a0
  ld s0, 0(sp)
  ld ra, 8(sp)
  addi sp, sp, 16
end;
{$elseif defined(cpuriscv32)}
function CallWithFrame(aFunc, aFrame: pointer): longint; assembler; nostackframe;
asm
  addi sp, sp, -16
  sw ra, 12(sp)
  sw s0, 8(sp)
  mv s0, a1
  jalr ra, a0
  lw s0, 8(sp)
  lw ra, 12(sp)
  addi sp, sp, 16
end;
{$elseif defined(cpui386)}
{$asmmode att}
function CallWithFrame(aFunc, aFrame: pointer): longint; register; assembler; nostackframe;
asm
  pushl %ebp
  subl $8, %esp
  movl %edx, %ebp
  call *%eax
  addl $8, %esp
  popl %ebp
end;
{$else}
{$asmmode att}
function CallWithFrame(aFunc, aFrame: pointer): longint; assembler; nostackframe;
asm
  pushq %rbp
  movq %rsi, %rbp
  call *%rdi
  popq %rbp
end;
{$endif}

{ Loads the library after recursing aLevel times with 64 KB of locals per level }
procedure LoadDeep(aLevel: longint);
var
  lBuf: array[0..65535] of byte;
begin
  FillChar(lBuf, SizeOf(lBuf), aLevel);
  if aLevel>0 then
    LoadDeep(aLevel-1)
  else
    gLib:=LoadLibrary('./libtlibwalk1a.so');
  if lBuf[0]<>byte(aLevel) then
    halt(10);
end;

function ThreadMain(aParam: pointer): ptrint;
begin
  gCount:=CallWithFrame(pointer(gFunc), NoFrame);
  ThreadMain:=0;
end;

var
  lThread: TThreadID;
begin
  LoadDeep(Depth);
  if gLib=NilHandle then
    begin
      writeln('Library load failed');
      halt(1);
    end;
  gFunc:=TRaiseFrameCount(GetProcAddress(gLib,'RaiseFrameCount'));
  if not assigned(gFunc) then
    begin
      writeln('RaiseFrameCount not found');
      halt(2);
    end;
  { the raise records the return addresses into RaiseFrameCount and into
    CallWithFrame }
  gCount:=CallWithFrame(pointer(gFunc), NoFrame);
  writeln('loading thread: ', gCount);
  if gCount<2 then
    halt(3);
  gCount:=-1;
  lThread:=BeginThread(@ThreadMain,nil);
  if lThread=TThreadID(0) then
    begin
      writeln('BeginThread failed');
      halt(5);
    end;
  if WaitForThreadTerminate(lThread,0)<>0 then
    begin
      writeln('the thread did not end normally');
      halt(6);
    end;
  writeln('other thread: ', gCount);
  if gCount<2 then
    halt(4);
  UnloadLibrary(gLib);
  writeln('ok');
end.
