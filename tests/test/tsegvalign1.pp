{ %target=linux }
{ %cpu=x86_64,i386 }

{ After a hardware fault the run-time error code (here ErrorProc) runs on a stack
  aligned as a call leaves it, whatever the stack pointer was at the fault; it gets
  the error number and the fault's address and frame pointer, and a frame on its
  frame pointer chain returns to the fault. ErrorProc leaves by longjmp, so no exception support is involved. }
program tsegvalign1;

{$mode objfpc}
{$asmmode att}
{$stackframes on}

var
  Env: jmp_buf;
  Misalign: PtrInt;
  GotErrNo: Longint;
  GotAddress: CodePointer;
  GotFrame, FaultFrame: Pointer;
  Linked: Boolean;
  Failures: Longint;

{ the stack pointer at the call that reached this routine, modulo 16 }
function CallSiteMisalign: PtrUInt; register; assembler; nostackframe;
asm
{$ifdef CPUX86_64}
  leaq 8(%rsp),%rax
  andq $15,%rax
{$else}
  leal 4(%esp),%eax
  andl $15,%eax
{$endif}
end;

{ whether a frame on the frame pointer chain from here returns to Addr with Frame
  as its caller's frame }
function LinkFound(Addr: CodePointer; Frame: Pointer): Boolean;
var
  f: Pointer;
  i: Longint;
begin
  LinkFound:=false;
  f:=get_frame;
  for i:=1 to 8 do
    begin
      if f=nil then
        exit;
      if (get_caller_addr(f)=Addr) and (get_caller_frame(f)=Frame) then
        begin
          LinkFound:=true;
          exit;
        end;
      f:=get_caller_frame(f);
    end;
end;

procedure CheckErrorProc(ErrNo: Longint; Address: CodePointer; Frame: Pointer);
begin
  Misalign:=CallSiteMisalign;
  GotErrNo:=ErrNo;
  GotAddress:=Address;
  GotFrame:=Frame;
  Linked:=LinkFound(Address,Frame);
  longjmp(Env,1);
end;

{ the faulting read, at this routine's first byte, reached by a jump with the
  accumulator 0 }
procedure FaultRead; assembler; nostackframe;
asm
{$ifdef CPUX86_64}
  movl (%rax),%eax
{$else}
  movl (%eax),%eax
{$endif}
end;

{ without a stack frame: stores the frame pointer to FrameOut^, takes Delta bytes
  off the stack pointer and faults }
procedure FaultFrameless(Delta: PtrUInt; FrameOut: PPointer); register; assembler; nostackframe;
asm
{$ifdef CPUX86_64}
  movq %rbp,(%rsi)
  subq %rdi,%rsp
  xorl %eax,%eax
  jmp FaultRead
{$else}
  movl %ebp,(%edx)
  subl %eax,%esp
  xorl %eax,%eax
  jmp FaultRead
{$endif}
end;

{ the same with the compiler's stack frame }
procedure FaultFramed(Delta: PtrUInt; FrameOut: PPointer); register; assembler;
asm
{$ifdef CPUX86_64}
  movq %rbp,(%rsi)
  subq %rdi,%rsp
  xorl %eax,%eax
  jmp FaultRead
{$else}
  movl %ebp,(%edx)
  subl %eax,%esp
  xorl %eax,%eax
  jmp FaultRead
{$endif}
end;

procedure Fail(Framed: Boolean; Delta: PtrUInt; const Msg: shortstring);
begin
  if Framed then
    write('framed')
  else
    write('frameless');
  writeln(', Delta ',Delta,': ',Msg);
  Inc(Failures);
end;

procedure TryAt(Framed: Boolean; Delta: PtrUInt);
begin
  Misalign:=-1;
  GotErrNo:=0;
  GotAddress:=nil;
  GotFrame:=nil;
  FaultFrame:=nil;
  Linked:=false;
  if Setjmp(Env)=0 then
    begin
      if Framed then
        FaultFramed(Delta,@FaultFrame)
      else
        FaultFrameless(Delta,@FaultFrame);
      Fail(Framed,Delta,'no fault');
    end
  else if Misalign<0 then
    Fail(Framed,Delta,'ErrorProc was not called')
  else
    begin
      if Misalign<>0 then
        Fail(Framed,Delta,'ErrorProc was called 16-byte misaligned');
      if GotErrNo<>216 then
        Fail(Framed,Delta,'the error number is not 216');
      if GotAddress<>CodePointer(@FaultRead) then
        Fail(Framed,Delta,'the address is not the faulting instruction''s');
      if GotFrame<>FaultFrame then
        Fail(Framed,Delta,'the frame is not the faulting routine''s');
      if not Linked then
        Fail(Framed,Delta,'no frame on the frame pointer chain returns to the fault');
    end;
end;

var
  Delta: Longint;
begin
  Failures:=0;
  { the observable, from an ordinary call }
  Misalign:=CallSiteMisalign;
  if Misalign<>0 then
    begin
      writeln('an ordinary call is made ',Misalign,' bytes off a 16-byte boundary');
      Inc(Failures);
    end;
  ErrorProc:=@CheckErrorProc;
  for Delta:=0 to 15 do
    begin
      TryAt(false,PtrUInt(Delta));
      TryAt(true,PtrUInt(Delta));
    end;
  if Failures<>0 then
    Halt(1);
  writeln('ok');
end.
