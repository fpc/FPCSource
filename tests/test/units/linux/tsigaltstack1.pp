{ %target=linux }
{ a signal handler installed with FpSigAction and SA_ONSTACK runs on the
  alternate signal stack (sigaltstack), with and without SA_SIGINFO; on x86_64
  FpSigAction did not set sa_restorer with SA_ONSTACK, so the kernel sent
  SIGSEGV instead of calling the handler }
program tsigaltstack1;

{$mode objfpc}{$h+}

uses
  BaseUnix, Syscall;

const
  ALT_STACK_SIZE = 65536;

type
{$packrecords c}
  { stack_t of the kernel }
  TAltStack = record
    ss_sp: pointer;
{$if defined(cpumips)}
    ss_size: size_t;
    ss_flags: cint;
{$else}
    ss_flags: cint;
    ss_size: size_t;
{$endif}
  end;
{$packrecords default}

var
  gAltStack: array[0..ALT_STACK_SIZE-1] of byte;
  gSeen: Boolean;
  gLocal: PtrUInt;


// Halt with aCode and write aMsg when aOk is false
procedure Check(aCode: Integer; aOk: Boolean; const aMsg: string);

begin
  if not aOk then
    begin
    writeln('check ',aCode,' failed: ',aMsg);
    halt(aCode);
    end;
end;


// Record the address of a local variable
procedure Handler(aSig: cint); cdecl;

var
  lLocal: Byte;

begin
  gLocal:=PtrUInt(@lLocal);
  gSeen:=True;
end;


// Record the address of a local variable
procedure InfoHandler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

var
  lLocal: Byte;

begin
  gLocal:=PtrUInt(@lLocal);
  gSeen:=True;
end;


// Install aHandler for aSig with SA_ONSTACK and aFlags, send aSig and check
// that the handler ran on the alternate stack
procedure Test(aCode: Integer; aSig: cint; aHandler: SigActionHandler; aFlags: cuint);

var
  lAct: SigActionRec;

begin
  FillChar(lAct,SizeOf(lAct),0);
  lAct.sa_handler:=aHandler;
  lAct.sa_flags:=SA_ONSTACK or aFlags;
  Check(aCode,FpSigAction(aSig,@lAct,nil)=0,'install handler');
  gSeen:=False;
  gLocal:=0;
  Check(aCode+1,FpKill(FpGetPid,aSig)=0,'kill self');
  Check(aCode+2,gSeen,'signal not delivered');
  Check(aCode+3,(gLocal>=PtrUInt(@gAltStack)) and (gLocal<PtrUInt(@gAltStack)+SizeOf(gAltStack)),
    'handler not on the alternate stack');
end;


var
  lStack: TAltStack;

begin
  lStack.ss_sp:=@gAltStack;
  lStack.ss_flags:=0;
  lStack.ss_size:=SizeOf(gAltStack);
  Check(1,Do_SysCall(syscall_nr_sigaltstack,TSysParam(@lStack),0)=0,'sigaltstack');

  Test(10,SIGUSR1,SigActionHandler(@Handler),0);
  Test(20,SIGUSR2,SigActionHandler(@InfoHandler),SA_SIGINFO);

  writeln('ok');
end.
