{ %target=linux }
{ %cpu=x86_64 }
{ TSigContext of x86_64 has the layout of the struct ucontext of the kernel up
  to the end of uc_mcontext (struct sigcontext), and Tfpstate the one of struct
  _fpstate_64; the fields are checked with a signal handler installed with
  SA_SIGINFO }
program tsigcontext1;

{$mode objfpc}{$h+}
{$asmmode att}

uses
  BaseUnix, Syscall;

const
  { arch/x86/include/uapi/asm/ucontext.h }
  UC_SIGCONTEXT_SS = 2;
  { selectors of the 64 bit user code and data segment }
  USER_CS = $33;
  USER_DS = $2b;
  R12_MAGIC = qword($1122334455667788);
  R13_MAGIC = qword($0102030405060708);
  { round down, all exceptions masked }
  MXCSR_TEST = $3f80;

type
  { stack_t of the kernel }
  TAltStack = record
    ss_sp: pointer;
    ss_flags: cint;
    ss_size: size_t;
  end;

var
  gSeen: Boolean;
  gContext: TSigContext;
  gFpState: Tfpstate;
  gHasFpState: Boolean;
  gRsp: PtrUInt;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


// Copy the context of the signal
procedure Handler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  gContext:=aContext^;
  gHasFpState:=Assigned(aContext^.fpstate);
  if gHasFpState then
    gFpState:=aContext^.fpstate^;
  gSeen:=True;
end;


// Send SIGUSR1 to aPid with the kill system call, with R12_MAGIC in r12 and
// R13_MAGIC in r13; the stack pointer at the system call is stored in gRsp
procedure KillWithRegs(aPid: cint); assembler; nostackframe;
asm
  pushq %r12
  pushq %r13
  movabsq $0x1122334455667788,%r12
  movabsq $0x0102030405060708,%r13
  movq %rsp,gRsp(%rip)
  movl $62,%eax
  movl $10,%esi
  syscall
  popq %r13
  popq %r12
end;


var
  lAct: SigActionRec;
  lOldMxcsr: dword;
  lStack: TAltStack;

begin
  { layout of struct ucontext and struct sigcontext }
  Check(1,PtrUInt(@PSigContext(nil)^.r8)=40,'offset of r8 is not 40 (uc_mcontext)');
  Check(2,PtrUInt(@PSigContext(nil)^.rip)=40+16*8,'offset of rip');
  Check(3,PtrUInt(@PSigContext(nil)^.cs)=40+18*8,'offset of cs');
  Check(4,PtrUInt(@PSigContext(nil)^.err)=40+152,'offset of err');
  Check(5,PtrUInt(@PSigContext(nil)^.fpstate)=40+184,'offset of fpstate');
  Check(6,SizeOf(TSigContext)=40+256,'size of TSigContext');
  { layout of struct _fpstate_64 }
  Check(7,PtrUInt(@Pfpstate(nil)^.mxcsr)=24,'offset of mxcsr');
  Check(8,PtrUInt(@Pfpstate(nil)^.st_space)=32,'offset of st_space');
  Check(9,PtrUInt(@Pfpstate(nil)^.xmm_space)=160,'offset of xmm_space');
  Check(10,SizeOf(Tfpstate)=512,'size of Tfpstate');

  FillChar(lAct,SizeOf(lAct),0);
  lAct.sa_handler:=SigActionHandler(@Handler);
  lAct.sa_flags:=SA_SIGINFO;
  Check(11,FpSigAction(SIGUSR1,@lAct,nil)=0,'install handler');

  { the alternate signal stack of the process, it is in uc_stack }
  FillChar(lStack,SizeOf(lStack),$55);
  Check(13,Do_SysCall(syscall_nr_sigaltstack,0,TSysParam(@lStack))=0,'sigaltstack');

  lOldMxcsr:=GetMXCSR;
  SetMXCSR(MXCSR_TEST);
  KillWithRegs(FpGetPid);
  SetMXCSR(lOldMxcsr);
  Check(12,gSeen,'SIGUSR1 not delivered');

  { uc_link, uc_stack }
  Check(20,gContext.uc_link=nil,'uc_link is not nil');
  Check(21,gContext.uc_stack.ss_sp=lStack.ss_sp,'uc_stack.ss_sp is $'+hexstr(gContext.uc_stack.ss_sp)+', expected $'+hexstr(lStack.ss_sp));
  Check(22,gContext.uc_stack.ss_size=lStack.ss_size,'uc_stack.ss_size is '+hexstr(gContext.uc_stack.ss_size,16)+', expected '+hexstr(lStack.ss_size,16));
  { ss_flags is not checked: without an alternate stack it is SS_DISABLE on
    Debian 13 (Linux 6.12), but 0 in the GitLab CI jobs, although
    sigaltstack returns SS_DISABLE there too }
  { registers }
  Check(30,gContext.r12=R12_MAGIC,'r12 is $'+hexstr(gContext.r12,16)+', expected $'+hexstr(R12_MAGIC,16));
  Check(31,gContext.r13=R13_MAGIC,'r13 is $'+hexstr(gContext.r13,16)+', expected $'+hexstr(R13_MAGIC,16));
  Check(32,gContext.rsp=gRsp,'rsp is $'+hexstr(gContext.rsp,16)+', expected $'+hexstr(gRsp,16));
  Check(33,(gContext.rip>PtrUInt(@KillWithRegs)) and (gContext.rip<PtrUInt(@KillWithRegs)+64),
    'rip is not in KillWithRegs');
  Check(34,gContext.rax=0,'rax (result of kill) is '+hexstr(gContext.rax,16));
  Check(35,gContext.cs=USER_CS,'cs is $'+hexstr(gContext.cs,4));
  { ss is set since Linux 4.6 }
  if (gContext.uc_flags and UC_SIGCONTEXT_SS)<>0 then
    Check(36,gContext.ss=USER_DS,'ss is $'+hexstr(gContext.ss,4));
  { fpstate }
  Check(40,gHasFpState,'fpstate is nil');
  Check(41,gFpState.mxcsr=MXCSR_TEST,'mxcsr is $'+hexstr(gFpState.mxcsr,8)+', expected $'+hexstr(MXCSR_TEST,8));

  writeln('ok');
end.
