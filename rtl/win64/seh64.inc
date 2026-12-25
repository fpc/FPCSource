{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2011 by Free Pascal development team

    Support for 64-bit Windows exception handling

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{ exception flags }
const
  EXCEPTION_UNWIND          = EXCEPTION_UNWINDING or EXCEPTION_EXIT_UNWIND or
                              EXCEPTION_TARGET_UNWIND or EXCEPTION_COLLIDED_UNWIND;

  CONTEXT_UNWOUND_TO_CALL   = $20000000;

  UNWIND_HISTORY_TABLE_SIZE = 12;

  UNW_FLAG_NHANDLER         = 0;

{$ifdef CPUAARCH64}
  ARM64_MAX_BREAKPOINTS     = 8;
  ARM64_MAX_WATCHPOINTS     = 2;
{$endif CPUAARCH64}

type
  PM128A=^M128A;
  M128A = record
    Low : QWord;
    High : Int64;
  end;

  PContext = ^TContext;

{$if defined(CPUX86_64)}
  TContext = record
    P1Home : QWord;
    P2Home : QWord;
    P3Home : QWord;
    P4Home : QWord;
    P5Home : QWord;
    P6Home : QWord;
    ContextFlags : DWord;
    MxCsr : DWord;
    SegCs : word;
    SegDs : word;
    SegEs : word;
    SegFs : word;
    SegGs : word;
    SegSs : word;
    EFlags : DWord;
    Dr0 : QWord;
    Dr1 : QWord;
    Dr2 : QWord;
    Dr3 : QWord;
    Dr6 : QWord;
    Dr7 : QWord;
    Rax : QWord;
    Rcx : QWord;
    Rdx : QWord;
    Rbx : QWord;
    Rsp : QWord;
    Rbp : QWord;
    Rsi : QWord;
    Rdi : QWord;
    R8 : QWord;
    R9 : QWord;
    R10 : QWord;
    R11 : QWord;
    R12 : QWord;
    R13 : QWord;
    R14 : QWord;
    R15 : QWord;
    Rip : QWord;
    Header : array[0..1] of M128A;
    Legacy : array[0..7] of M128A;
    Xmm0 : M128A;
    Xmm1 : M128A;
    Xmm2 : M128A;
    Xmm3 : M128A;
    Xmm4 : M128A;
    Xmm5 : M128A;
    Xmm6 : M128A;
    Xmm7 : M128A;
    Xmm8 : M128A;
    Xmm9 : M128A;
    Xmm10 : M128A;
    Xmm11 : M128A;
    Xmm12 : M128A;
    Xmm13 : M128A;
    Xmm14 : M128A;
    Xmm15 : M128A;
    VectorRegister : array[0..25] of M128A;
    VectorControl : QWord;
    DebugControl : QWord;
    LastBranchToRip : QWord;
    LastBranchFromRip : QWord;
    LastExceptionToRip : QWord;
    LastExceptionFromRip : QWord;
  end;

  { This is a simplified definition, only array part of unions }
  PKNONVOLATILE_CONTEXT_POINTERS=^KNONVOLATILE_CONTEXT_POINTERS;
  KNONVOLATILE_CONTEXT_POINTERS=record
    FloatingContext: array[0..15] of PM128A;
    IntegerContext: array[0..15] of PQWord;
  end;
{$elseif defined(CPUAARCH64)}
  TContext = record
    ContextFlags: DWord;
    Cpsr: DWord;
    X0: QWord;
    X1: QWord;
    X2: QWord;
    X3: QWord;
    X4: QWord;
    X5: QWord;
    X6: QWord;
    X7: QWord;
    X8: QWord;
    X9: QWord;
    X10: QWord;
    X11: QWord;
    X12: QWord;
    X13: QWord;
    X14: QWord;
    X15: QWord;
    X16: QWord;
    X17: QWord;
    X18: QWord;
    X19: QWord;
    X20: QWord;
    X21: QWord;
    X22: QWord;
    X23: QWord;
    X24: QWord;
    X25: QWord;
    X26: QWord;
    X27: QWord;
    X28: QWord;
    Fp: QWord;
    Lr: QWord;
    Sp: QWord;
    Pc: QWord;
    V: array[0..31] of M128A;
    Fpcr: DWord;
    Fpsr: DWord;
    Bcr: array[0..ARM64_MAX_BREAKPOINTS-1] of DWord;
    Bvr: array[0..ARM64_MAX_BREAKPOINTS-1] of QWord;
    Wcr: array[0..ARM64_MAX_WATCHPOINTS-1] of DWord;
    Wvr: array[0..ARM64_MAX_WATCHPOINTS-1] of QWord;
  end;

  { This is a simplified definition, only array part of unions }
  PKNONVOLATILE_CONTEXT_POINTERS=^KNONVOLATILE_CONTEXT_POINTERS;
  KNONVOLATILE_CONTEXT_POINTERS=record
    IntegerContext: array[0..11] of PQWord;
    FloatingContext: array[0..7] of PM128A;
  end;
{$endif NOT (X86_64 or AARCH64)}

  PExceptionPointers = ^TExceptionPointers;
  TExceptionPointers = record
    ExceptionRecord   : PExceptionRecord;
    ContextRecord     : PContext;
  end;


  EXCEPTION_ROUTINE = function(
    var ExceptionRecord: TExceptionRecord;
    EstablisherFrame: Pointer;
    var ContextRecord: TContext;
    DispatcherContext: Pointer ): EXCEPTION_DISPOSITION;

  PRUNTIME_FUNCTION=^RUNTIME_FUNCTION;
{$if defined(CPUX86_64)}
  RUNTIME_FUNCTION=record
    BeginAddress: DWORD;
    EndAddress: DWORD;
    UnwindData: DWORD;
  end;
{$elseif defined(CPUAARCH64)}
  RUNTIME_FUNCTION=record
    BeginAddress: DWORD;
    UnwindData: DWORD;
  end;
{$endif}

  UNWIND_HISTORY_TABLE_ENTRY=record
    ImageBase: QWord;
    FunctionEntry: PRUNTIME_FUNCTION;
  end;

  PUNWIND_HISTORY_TABLE=^UNWIND_HISTORY_TABLE;
  UNWIND_HISTORY_TABLE=record
    Count: DWORD;
    Search: Byte;
    RaiseStatusIndex: Byte;
    Unwind: Byte;
    Exception: Byte;
    LowAddress: QWord;
    HighAddress: QWord;
    Entry: array[0..UNWIND_HISTORY_TABLE_SIZE-1] of UNWIND_HISTORY_TABLE_ENTRY;
  end;

  PDispatcherContext = ^TDispatcherContext;
  TDispatcherContext = record
    ControlPc: QWord;
    ImageBase: QWord;
    FunctionEntry: PRUNTIME_FUNCTION;
    EstablisherFrame: QWord;
    TargetIp: QWord;
    ContextRecord: PContext;
    LanguageHandler: EXCEPTION_ROUTINE;
    HandlerData: Pointer;
    HistoryTable: PUNWIND_HISTORY_TABLE;
    ScopeIndex: DWord;
{$if defined(CPUX86_64)}
    Fill0: DWord;
{$elseif defined(CPUAARCH64)}
    ControlPCIsUnwound: Byte;
    NonVolatileRegisters: PByte;
{$endif}
  end;

procedure RtlCaptureContext(var ctx: TContext); stdcall;
  external 'kernel32.dll' name 'RtlCaptureContext';

function RtlCaptureStackBackTrace(
  FramesToSkip: DWORD;
  FramesToCapture: DWORD;
  var BackTrace: Pointer;
  BackTraceHash: PDWORD): Word; stdcall;
  external 'kernel32.dll' name 'RtlCaptureStackBackTrace';

function RtlLookupFunctionEntry(
  ControlPC: QWord;
  out ImageBase: QWord;
  HistoryTable: PUNWIND_HISTORY_TABLE): PRUNTIME_FUNCTION;
  external 'kernel32.dll' name 'RtlLookupFunctionEntry';

function RtlVirtualUnwind(
  HandlerType: DWORD;
  ImageBase: QWord;
  ControlPc: QWord;
  FunctionEntry: PRUNTIME_FUNCTION;
  var ContextRecord: TContext;
  HandlerData: PPointer;
  EstablisherFrame: PQWord;
  ContextPointers: PKNONVOLATILE_CONTEXT_POINTERS): EXCEPTION_ROUTINE;
  external 'kernel32.dll' name 'RtlVirtualUnwind';

procedure RtlUnwindEx(
  TargetFrame: Pointer;
  TargetIp: Pointer;
  ExceptionRecord: PExceptionRecord;
  ReturnValue: Pointer;
  OriginalContext: PContext;  { scratch space, initial contents ignored }
  HistoryTable: PUNWIND_HISTORY_TABLE);
  external 'kernel32.dll' name 'RtlUnwindEx';


{ FPC specific stuff }
{$ifdef SYSTEM_USE_WIN_SEH}

function ContextGetIP(const Context: TContext): PtrUInt; inline;
begin
{$if defined(CPUX86_64)}
  Result := Context.Rip;
{$elseif defined(CPUAARCH64)}
  Result := Context.Pc;
{$endif}
end;

procedure ContextSetIP(var Context: TContext; IP: PtrUInt); inline;
begin
{$if defined(CPUX86_64)}
  Context.Rip := IP;
{$elseif defined(CPUAARCH64)}
  Context.Pc := IP;
{$endif}
end;

function ContextGetFP(const Context: TContext): PtrUInt; inline;
begin
{$if defined(CPUX86_64)}
  Result := Context.Rbp;
{$elseif defined(CPUAARCH64)}
  Result := Context.Fp;
{$endif}
end;

const
  SCOPE_FINALLY=0;
  SCOPE_CATCHALL=1;
  SCOPE_IMPLICIT=2;

type
  PScopeRec=^TScopeRec;
  TScopeRec=record
    Typ: DWord;        { SCOPE_FINALLY: finally code in RvaHandler
                         SCOPE_CATCHALL: unwinds to RvaEnd, RvaHandler is the end of except block
                         SCOPE_IMPLICIT: finally code in RvaHandler, unwinds to RvaEnd
                         otherwise: except with 'on' stmts, value is RVA of filter data }
    RvaStart: DWord;
    RvaEnd: DWord;
    RvaHandler: DWord;
  end;


function CaptureBacktrace(skipframes,count:sizeint;frames:PCodePointer):sizeint;
begin
  { skipframes is increased because this function adds a call level }
  Result:=RtlCaptureStackBackTrace(skipframes+1,count,frames^,nil);
end;

{$push}
{$codealign localmin=16}          { TContext record requires this: RtlVirtualUnwind stores to it aligned }
{ note: context must be passed by value, so modifications are made to a local copy }
function GetBacktrace(Context: TContext; StartingFrame: Pointer; out Frames: PPointer): Longint;
var
  UnwindHistory: UNWIND_HISTORY_TABLE;
  RuntimeFunction: PRUNTIME_FUNCTION;
  HandlerData: Pointer;
  EstablisherFrame: QWord;
  ImageBase: QWord;
  FrameCount,FrameBufSize: Longint;
  NewFrames: PCodePointer;
begin
  FillChar(UnwindHistory,sizeof(UNWIND_HISTORY_TABLE),0);
  UnwindHistory.Unwind:=1;

  FrameCount:=0;
  FrameBufSize:=0;
  Frames:=nil;
  repeat
    RuntimeFunction:=RtlLookupFunctionEntry(ContextGetIP(Context), ImageBase, @UnwindHistory);

    if Assigned(RuntimeFunction) then
      RtlVirtualUnwind(UNW_FLAG_NHANDLER, ImageBase, ContextGetIP(Context),
        RuntimeFunction, Context, @HandlerData, @EstablisherFrame, nil)
    else  { a leaf function }
    begin
{$if defined(CPUX86_64)}
      Context.Rip:=PQWord(Context.Rsp)^;
      Inc(Context.Rsp, sizeof(Pointer));
{$elseif defined(CPUAARCH64)}
      { For leaf function on Windows ARM64, return address is at LR(X30). Add
        CONTEXT_UNWOUND_TO_CALL flag to avoid unwind ambiguity for tailcall on
        ARM64, because padding after tailcall is not guaranteed.
        Source: https://chromium.googlesource.com/chromium/src/base/+/master/profiler/win32_stack_frame_unwinder.cc#116 }
      Context.Pc:=Context.Lr;
      Context.ContextFlags := Context.ContextFlags or CONTEXT_UNWOUND_TO_CALL;
{$else}
      ContextSetIP(Context,0);
{$endif}
    end;

    if (ContextGetIP(Context)=0) or (FrameCount>=RaiseMaxFrameCount) then
      break;

    { The StartingFrame provides a way to skip several initial calls.
      It's better to specify the number of skipped calls directly,
      because the very purpose of this function is to retrieve stacktrace
      even in optimized code (i.e. without rbp-based frames). But that's
      limited by factors such as 'raise' syntax. }

    if (Pointer(ContextGetFP(Context))>StartingFrame) or (FrameCount>0) then
    begin
      if (FrameCount>=FrameBufSize) then
        begin
          NewFrames:=GrowExceptFrames(PCodePointer(Frames),FrameCount,FrameBufSize+16);
          if NewFrames=nil then
            break;
          Frames:=PPointer(NewFrames);
          Inc(FrameBufSize,16);
        end;
      Frames[FrameCount]:=Pointer(ContextGetIP(Context));
      Inc(FrameCount);
    end;
  until False;
  Result:=FrameCount;
end;
{$pop}


function RunErrorCodeSEH(const rec: TExceptionRecord; const context: TContext): Longint;
begin
  result:=RunErrorCode(rec);
{$if defined(CPUX86_64)}
  if (result=-255) then
    TranslateMxcsr(context.MxCsr,result);
{$endif}
end;


{$push}
{$codealign localmin=16}          { TContext record requires this }
procedure fpc_RaiseException(Obj: TObject; AnAddr,AFrame: Pointer); [public,alias: 'FPC_RAISEEXCEPTION']; compilerproc;
var
  ctx: TContext;
  args: array[0..3] of PtrUint;
begin
  RtlCaptureContext(ctx);
  args[0]:=PtrUint(AnAddr);
  args[1]:=PtrUint(Obj);
  args[2]:=GetBacktrace(ctx,AFrame,PPointer(args[3]));
  if Assigned(RaiseProc) then
    RaiseProc(Obj,AnAddr,Longint(args[2]),PCodePointer(args[3]));
  RaiseException(FPC_EXCEPTION_CODE,EXCEPTION_NONCONTINUABLE,4,@args[0]);
end;

var
  LocalUnwindMarker: Byte;

procedure _fpc_local_unwind(frame,target: Pointer);[public,alias:'_FPC_local_unwind'];compilerproc;
var
  ctx: TContext;
  rec: TExceptionRecord;
begin
  { a STATUS_UNWIND record with the marker IsLocalUnwind checks }
  FillChar(rec,SizeOf(rec),0);
  rec.ExceptionCode:=STATUS_UNWIND;
  rec.NumberParameters:=1;
  rec.ExceptionInformation[0]:=@LocalUnwindMarker;
  RtlUnwindEx(frame,target,@rec,nil,@ctx,nil);
end;
{$pop}

procedure fpc_reraise; [public,alias:'FPC_RERAISE']; compilerproc;
var
  hp : PExceptObject;
  args: array[0..3] of PtrUint;
begin
  hp:=ExceptObjectStack;
  args[0]:=PtrUint(hp^.addr);               { copy and clear the exception stack top }
  args[1]:=PtrUint(hp^.FObject);
  args[2]:=hp^.FrameCount;
  args[3]:=PtrUint(hp^.Frames);
  hp^.refcount:=0;
  hp^.FObject:=nil;
  hp^.Frames:=nil;
  RaiseException(FPC_EXCEPTION_CODE,EXCEPTION_NONCONTINUABLE,4,@args[0]);
end;

{ ends an except block. The exception it handled is destroyed while its entry
  is still on the stack, emptied as fpc_reraise leaves it: an exception out of
  the destructor is raised inside the except block, and when it leaves the
  block __FPC_specific_handler takes this entry off the stack, and not the
  entry of an exception handled further out }
procedure fpc_doneexception;[public,alias:'FPC_DONEEXCEPTION'] compilerproc;
var
  hp : PExceptObject;
  obj : TObject;
begin
  hp:=ExceptObjectStack;
  if hp^.refcount=0 then
    obj:=hp^.FObject
  else
    obj:=nil;
  hp^.FObject:=nil;
  obj.Free;
  Internal_PopObjectStack;
end;


{$ifdef DEBUG_SEH}
procedure PrintScope(idx: integer; scope: PScopeRec);
begin
  if IsConsole then
  begin
    write(stderr,'Scope #',idx,' ',hexstr(Scope^.RvaStart,8),' - ',hexStr(Scope^.RvaEnd,8));
    writeln(stderr,' type=',Scope^.Typ);
  end;
end;
{$endif DEBUG_SEH}

{ destroys an exception object that the handler releases -- a handled one whose
  except block the unwind leaves, or one that another exception abandoned: an
  exception out of its destructor, and out of that one's, is destroyed here and
  goes no further, while the exception being dispatched goes on. While a
  destructor runs, an emptied entry is on top of the stack, so RaiseList shows
  no exception there. }
procedure FreeReleasedException(obj: TObject);
var
  o: TObject;
  lEmpty: TExceptObject;
  lPrev: PExceptObject;
begin
  while assigned(obj) do
  begin
    o:=obj;
    obj:=nil;
    FillChar(lEmpty,SizeOf(lEmpty),0);
    lEmpty.Next:=ExceptObjectStack;
    ExceptObjectStack:=@lEmpty;
    try
      o.Free;
    except
      obj:=TObject(AcquireExceptionObject);
    end;
    if ExceptObjectStack=@lEmpty then
      ExceptObjectStack:=lEmpty.Next
    else
    begin
      lPrev:=ExceptObjectStack;
      while assigned(lPrev) and (lPrev^.Next<>@lEmpty) do
        lPrev:=lPrev^.Next;
      if assigned(lPrev) then
        lPrev^.Next:=lEmpty.Next;
    end;
  end;
end;


{ Remove the entries below the top of the exception object stack whose unwind
  was in progress deeper on the stack than aFrame, freeing their frames and the
  exception objects that were not acquired. }
procedure ReleaseAbandonedExceptions(aFrame: Pointer);
var
  lTop, lPrev, lEntry: PExceptObject;
  lObj: TObject;
begin
  lTop:=ExceptObjectStack;
  lPrev:=lTop;
  lEntry:=lTop^.Next;
  while lEntry<>nil do
  begin
    if (lEntry^.UnwindFrame=nil) or (PtrUInt(lEntry^.UnwindFrame)>PtrUInt(aFrame)) then
      lPrev:=lEntry
    else
    begin
      lPrev^.Next:=lEntry^.Next;
      if (lEntry^.refcount=0) and (lEntry^.FObject<>lTop^.FObject) then
        lObj:=lEntry^.FObject
      else
        lObj:=nil;
      if assigned(lEntry^.Frames) then
        freemem(lEntry^.Frames);
      ReleaseExceptEntry(lEntry);
      FreeReleasedException(lObj);
    end;
    lEntry:=lPrev^.Next;
  end;
end;


{ Remove the entry of the exception handled by the except block the unwind leaves:
  the entry below the exception leaving it, or the top entry for an unwind not
  started by Pascal code. Its frames are freed, and its exception object unless
  it was acquired or is the object on top of the stack. }
procedure ReleaseHandledException;
var
  lTop, lPrev, lEntry: PExceptObject;
  lObj: TObject;
begin
  lTop:=ExceptObjectStack;
  if lTop=nil then
    exit;
  if assigned(lTop^.UnwindFrame) then
  begin
    lPrev:=lTop;
    lEntry:=lTop^.Next;
  end
  else
  begin
    lPrev:=nil;
    lEntry:=lTop;
  end;
  if lEntry=nil then
    exit;
  if lPrev=nil then
    ExceptObjectStack:=lEntry^.Next
  else
    lPrev^.Next:=lEntry^.Next;
  if (lEntry^.refcount=0) and ((lEntry=lTop) or (lEntry^.FObject<>lTop^.FObject)) then
    lObj:=lEntry^.FObject
  else
    lObj:=nil;
  if assigned(lEntry^.Frames) then
    freemem(lEntry^.Frames);
  ReleaseExceptEntry(lEntry);
  erroraddr:=nil;
  FreeReleasedException(lObj);
end;


{ whether rec is the unwind of an exit, break or continue, started by
  _fpc_local_unwind }
function IsLocalUnwind(const rec: TExceptionRecord): Boolean;
begin
  result:=(rec.ExceptionCode=STATUS_UNWIND) and (rec.NumberParameters=1) and
    (rec.ExceptionInformation[0]=@LocalUnwindMarker);
end;


{ Push the exception of rec on the exception object stack for the handler
  established at aFrame. }
function PushException(var rec: TExceptionRecord; var context: TContext;
  out obj: TObject; AcceptNull: Boolean; aFrame: Pointer): Boolean;
var
  adr: Pointer;
  Exc: PExceptObject;
  Frames: PPointer;
  FrameCount: Longint;
  code: Longint;
begin
  Adr:=rec.ExceptionInformation[0];
  Obj:=TObject(rec.ExceptionInformation[1]);
  Framecount:=Longint(PtrUInt(rec.ExceptionInformation[2]));
  Frames:=rec.ExceptionInformation[3];

  if rec.ExceptionCode<>FPC_EXCEPTION_CODE then
  begin
    Obj:=nil;
    Result:=False;
    code:=RunErrorCodeSEH(rec,context);
    if Assigned(ExceptObjProc) then
      Obj:=TObject(TExceptObjProc(ExceptObjProc)(abs(code),rec));
    if (Obj=nil) and (not AcceptNull) then
      Exit;
    adr:=rec.ExceptionAddress;
    FrameCount:=GetBacktrace(context,nil,Frames);
    if code<0 then
      SysResetFPU;
  end;

  Exc:=AllocExceptEntry(adr,nil);
  Exc^.FObject:=Obj;
  Exc^.Addr:=adr;
  Exc^.Frames:=Frames;
  Exc^.FrameCount:=FrameCount;
  Exc^.Refcount:=0;
  Exc^.UnwindFrame:=nil;
  { link to RaiseList }
  Exc^.Next:=ExceptObjectStack;
  ExceptObjectStack:=Exc;
  ReleaseAbandonedExceptions(aFrame);
  Result:=True;
end;

{ This is an outermost exception handler, installed using assembler around the
  entrypoint and thread procedures. Its sole purpose is to provide sensible exitcode. }
function __FPC_default_handler(
  var rec: TExceptionRecord;
  frame: Pointer;
  var context: TCONTEXT;
  var dispatch: TDispatcherContext): EXCEPTION_DISPOSITION; [public,alias:'__FPC_DEFAULT_HANDLER'];
label L1;
var
  exc: PExceptObject;
  obj: TObject;
  hstdout: ^text;
  i,code: Longint;
  UnwindMarker: Pointer;
begin
  if (rec.ExceptionFlags and EXCEPTION_UNWIND)=0 then
  begin
{$ifdef CPUX86_64}
    { Athlon prefetch bug? }
    if (rec.ExceptionCode=STATUS_ACCESS_VIOLATION) and is_prefetch(pointer(ContextGetIP(Context))) then
    begin
      result:=ExceptionContinueExecution;
      exit;
    end;
{$endif CPUX86_64}
    PushException(rec,context,obj,True,frame);
    { its unwind is in progress until it reaches this frame }
    ExceptObjectStack^.UnwindFrame:=@UnwindMarker;
    RtlUnwindEx(frame, @L1, @rec, nil, dispatch.ContextRecord, dispatch.HistoryTable);
  end
  else if (rec.ExceptionFlags and EXCEPTION_TARGET_UNWIND)<>0 then
  begin
    Exc:=ExceptObjectStack;
    Exc^.UnwindFrame:=nil;
    if Exc^.FObject=nil then
    begin
      hstdout:=@stdout;
      code:=abs(RunErrorCodeSEH(rec,context));
      Writeln(hstdout^,'Runtime error ',code,' at $',hexstr(Exc^.addr));
      Writeln(hstdout^,BackTraceStrFunc(Exc^.Addr));
      if (Exc^.FrameCount>0) then
      begin
        for i:=0 to Exc^.FrameCount-1 do
          Writeln(hstdout^,BackTraceStrFunc(Exc^.Frames[i]));
      end;
      Writeln(hstdout^,'');
      ErrorCode:=word(code);
      Halt(code);
    end
    else
    begin
      { if ExceptObjProc=nil, ExceptProc is typically also nil,
        so we cannot make much use of this backtrace }
      if Assigned(ExceptProc) then
      begin
        ExceptProc(Exc^.FObject,Exc^.Addr,Exc^.FrameCount,Exc^.Frames);
        FreeUnhandledException(True);
        Halt(217);
      end;
L1:
      { RtlUnwindEx above resets execution context to the point where the handler
        was installed, i.e. main_wrapper. It makes exiting this procedure no longer
        possible. Halting is the only possible action here.
        Furthermore, this is not expected to execute at all, because the above block
        definitely halts. }
      Halt(217);
    end;
  end;
  result:=ExceptionContinueSearch;
end;


{ This handler is installed by compiler for every try..finally and try..except statement,
  including implicit ones. }
function __FPC_specific_handler(
  var rec: TExceptionRecord;
  frame: Pointer;
  var context: TCONTEXT;
  var dispatch: TDispatcherContext): EXCEPTION_DISPOSITION; [public,alias:'__FPC_specific_handler'];

var
  TargetRva,ControlRva: DWord;
  scope: PScopeRec;
  scopeIdx: DWord;
  TargetAddr: Pointer;
  obj:TObject;
begin
{$ifdef DEBUG_SEH}
  if IsConsole then
  begin
    writeln(stderr,'Exception handler for ',BacktraceStrFunc(Pointer(dispatch.FunctionEntry^.BeginAddress+dispatch.ImageBase)));
    writeln(stderr,'Code=', hexstr(rec.ExceptionCode,8),' Flags=',hexstr(rec.ExceptionFlags,2), ' CtrlPc=',hexstr(dispatch.ControlPc,16));
  end;
{$endif DEBUG_SEH}
  result:=ExceptionContinueSearch;
  ControlRva:=dispatch.ControlPc-dispatch.ImageBase;
  ScopeIdx:=dispatch.ScopeIndex;
  if (rec.ExceptionFlags and EXCEPTION_UNWIND)=0 then
  begin
    while ScopeIdx<PDWord(dispatch.HandlerData)^ do
    begin
      scope:=@PScopeRec(dispatch.HandlerData+sizeof(Dword))[ScopeIdx];
{$ifdef DEBUG_SEH}
      PrintScope(ScopeIdx, scope);
{$endif DEBUG_SEH}
      if (ControlRva>=scope^.RvaStart) and (ControlRva<scope^.RvaEnd) and
        (scope^.Typ<>SCOPE_FINALLY)then
      begin
{$ifdef CPUX86_64}
        { Athlon prefetch bug? }
        if (rec.ExceptionCode=STATUS_ACCESS_VIOLATION) and is_prefetch(pointer(ContextGetIP(Context))) then
        begin
          result:=ExceptionContinueExecution;
          exit;
        end;
{$endif CPUX86_64}

        if scope^.Typ>SCOPE_IMPLICIT then  // filtering needed
        begin
          TargetAddr:=FilterException(rec,dispatch.ImageBase,scope^.Typ,abs(RunErrorCodeSEH(rec,context)));
          if TargetAddr=nil then
          begin
            Inc(ScopeIdx);
            Continue;
          end;
        end
        else
          TargetAddr:=Pointer(scope^.RvaEnd+dispatch.ImageBase);
{$ifdef DEBUG_SEH}
        if IsConsole then
          writeln(stderr,'match at scope #',scopeIdx,', unwind target=',hexstr(TargetAddr));
{$endif DEBUG_SEH}
        if not PushException(rec,context,obj,Scope^.Typ=SCOPE_IMPLICIT,frame) then
          Exit;
        ExceptObjectStack^.UnwindFrame:=@TargetAddr;

        { Does not return, control is transferred to TargetAddr,
          obj is placed into RAX. }
        RtlUnwindEx(frame, TargetAddr, @rec, obj, dispatch.ContextRecord, dispatch.HistoryTable);
      end;
      Inc(ScopeIdx);
    end;
  end
  else
  begin
    TargetRva:=dispatch.TargetIp-dispatch.ImageBase;
{$ifdef DEBUG_SEH}
    if IsConsole then
      writeln(stderr,'Unwind, TargetRva=',hexstr(TargetRva,8),' CtrlRva=',hexstr(ControlRva,8),' idx=',ScopeIdx);
{$endif DEBUG_SEH}
    while ScopeIdx<PDword(dispatch.HandlerData)^ do
    begin
      scope:=@PScopeRec(dispatch.HandlerData+sizeof(Dword))[ScopeIdx];
{$ifdef DEBUG_SEH}
      PrintScope(scopeIdx, scope);
{$endif DEBUG_SEH}
      if (ControlRva>=scope^.RvaStart) and (ControlRva<scope^.RvaEnd) and
         ((scope^.Typ=SCOPE_FINALLY) or (scope^.Typ=SCOPE_IMPLICIT)) then
      begin
        if (TargetRva>=scope^.RvaStart) and (TargetRva<scope^.RvaEnd) and
          ((rec.ExceptionFlags and EXCEPTION_TARGET_UNWIND)<>0) then
        begin
          Break;
        end;

        dispatch.ScopeIndex:=ScopeIdx+1;
{$ifdef DEBUG_SEH}
        if IsConsole then
          writeln(stderr,'calling handler @',hexstr(dispatch.imagebase+scope^.RvaHandler,16));
{$endif DEBUG_SEH}
        TUnwindProc(dispatch.ImageBase+scope^.RvaHandler)(ContextGetFP(context));
      end
      { the unwind leaves the 'except' block: release the exception it handles }
      else if (ControlRva>=scope^.RvaEnd) and (ControlRva<scope^.RvaHandler) and
        ((scope^.Typ=SCOPE_CATCHALL) or (scope^.Typ>SCOPE_IMPLICIT)) and
        not (((rec.ExceptionFlags and EXCEPTION_TARGET_UNWIND)<>0) and
             (TargetRva>=scope^.RvaEnd) and (TargetRva<scope^.RvaHandler)) and
        not IsLocalUnwind(rec) then
      begin
        dispatch.ScopeIndex:=ScopeIdx+1;
        ReleaseHandledException;
      end;
      Inc(ScopeIdx);
    end;
    { the unwind has reached its target: its exception, if any, is handled from now on }
    if ((rec.ExceptionFlags and EXCEPTION_TARGET_UNWIND)<>0) and
      not IsLocalUnwind(rec) and assigned(ExceptObjectStack) then
      ExceptObjectStack^.UnwindFrame:=nil;
  end;
end;
{$endif SYSTEM_USE_WIN_SEH}

