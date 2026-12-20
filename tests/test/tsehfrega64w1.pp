{ %CPU=aarch64 }
{ %TARGET=win64 }

{ The assembler reader accepts d8 - d15 in .seh_savefreg, .seh_savefreg_x,
  .seh_savefregp and .seh_savefregp_x, and the unwind codes it writes restore
  those registers: Probe saves d8, d9, d10, d12, d14 and d15 with all four
  forms; the program asks the system's unwinder to unwind Probe from the nop
  after its prologue, on a stack of its own holding a known value in each save
  slot, and checks that each register gets the value of its slot and that the
  stack pointer ends above the saved area. Probe itself is never run.
  Exit code 2: Probe's code is not as expected, so the test no longer tests
  anything and must be adapted }
program tsehfrega64w1;

{$mode objfpc}

type
  TNeon128 = record
    Lo, Hi: QWord;
  end;

  PArm64Context = ^TArm64Context;
  TArm64Context = record
    ContextFlags: DWord;
    Cpsr: DWord;
    X: array[0..28] of QWord;
    Fp, Lr, Sp, Pc: QWord;
    V: array[0..31] of TNeon128;
    Fpcr, Fpsr: DWord;
    Bcr: array[0..7] of DWord;
    Bvr: array[0..7] of QWord;
    Wcr: array[0..1] of DWord;
    Wvr: array[0..1] of QWord;
  end;

  PRuntimeFunction = ^TRuntimeFunction;
  TRuntimeFunction = record
    BeginAddress, UnwindData: DWord;
  end;

const
  CONTEXT_ARM64_FULL = $00400007;
  NopCode = $D503201F;

function RtlLookupFunctionEntry(pc: PtrUInt; var imagebase: PtrUInt;
  history: pointer): PRuntimeFunction; stdcall;
  external 'kernel32.dll' name 'RtlLookupFunctionEntry';

function RtlVirtualUnwind(handlertype: DWord; imagebase, pc: PtrUInt;
  entry: PRuntimeFunction; context: pointer; handlerdata: PPointer;
  establisherframe: PPtrUInt; contextpointers: pointer): pointer; stdcall;
  external 'kernel32.dll' name 'RtlVirtualUnwind';

procedure Probe; assembler; nostackframe;
asm
  stp d8, d9, [sp, #-64]!
  .seh_savefregp_x d8, d9, -64
  stp d14, d15, [sp, #16]
  .seh_savefregp d14, d15, 16
  str d10, [sp, #32]
  .seh_savefreg d10, 32
  str d12, [sp, #-16]!
  .seh_savefreg_x d12, -16
  .seh_endprologue
  nop
  ldr d12, [sp], #16
  ldr d10, [sp, #32]
  ldp d14, d15, [sp, #16]
  ldp d8, d9, [sp], #64
end;

procedure Check(ok: boolean; const what: string);
begin
  if not ok then
    begin
      writeln('wrong: ',what);
      halt(1);
    end;
end;

var
  ctxbuf: array[0..sizeof(TArm64Context)+15] of byte;
  stack: array[0..511] of byte;
  ctx: PArm64Context;
  imagebase, pc, sp, saved, frame: PtrUInt;
  entry: PRuntimeFunction;
  handlerdata: pointer;
begin
  { the nop after the four stores }
  pc:=PtrUInt(@Probe)+16;
  if PDWord(pc)^<>NopCode then
    begin
      writeln('unexpected code in Probe: ',hexstr(PDWord(pc)^,8));
      halt(2);
    end;
  imagebase:=0;
  entry:=RtlLookupFunctionEntry(pc,imagebase,nil);
  if entry=nil then
    begin
      writeln('Probe has no unwind information');
      halt(2);
    end;
  fillchar(stack,sizeof(stack),0);
  sp:=(PtrUInt(@stack[128])+15) and not PtrUInt(15);
  { d12 at sp, then the 64 bytes .seh_savefregp_x allocated }
  PQWord(sp)^:=$1212121212121212;
  saved:=sp+16;
  PQWord(saved)^:=$0808080808080808;
  PQWord(saved+8)^:=$0909090909090909;
  PQWord(saved+16)^:=$1414141414141414;
  PQWord(saved+24)^:=$1515151515151515;
  PQWord(saved+32)^:=$1010101010101010;
  ctx:=PArm64Context((PtrUInt(@ctxbuf)+15) and not PtrUInt(15));
  fillchar(ctx^,sizeof(ctx^),0);
  ctx^.ContextFlags:=CONTEXT_ARM64_FULL;
  ctx^.Pc:=pc;
  ctx^.Sp:=sp;
  ctx^.Lr:=PtrUInt(@Check);
  handlerdata:=nil;
  frame:=0;
  RtlVirtualUnwind(0,imagebase,pc,entry,ctx,@handlerdata,@frame,nil);
  Check(ctx^.Sp=saved+64,'stack pointer $'+hexstr(ctx^.Sp,16)+', expected $'+hexstr(saved+64,16));
  Check(ctx^.Pc=PtrUInt(@Check),'pc $'+hexstr(ctx^.Pc,16));
  Check(ctx^.V[8].Lo=$0808080808080808,'d8 $'+hexstr(ctx^.V[8].Lo,16));
  Check(ctx^.V[9].Lo=$0909090909090909,'d9 $'+hexstr(ctx^.V[9].Lo,16));
  Check(ctx^.V[10].Lo=$1010101010101010,'d10 $'+hexstr(ctx^.V[10].Lo,16));
  Check(ctx^.V[12].Lo=$1212121212121212,'d12 $'+hexstr(ctx^.V[12].Lo,16));
  Check(ctx^.V[14].Lo=$1414141414141414,'d14 $'+hexstr(ctx^.V[14].Lo,16));
  Check(ctx^.V[15].Lo=$1515151515151515,'d15 $'+hexstr(ctx^.V[15].Lo,16));
  Check(ctx^.V[11].Lo=0,'d11 changed');
  Check(ctx^.V[13].Lo=0,'d13 changed');
  writeln('ok');
end.
