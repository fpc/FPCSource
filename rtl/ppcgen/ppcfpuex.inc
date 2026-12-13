{$ifndef FPUNONE}

const
  InvalidOperationMask = %10000000;
  OverflowMask         = %01000000;
  UnderflowMask        = %00100000;
  ZeroDivideMask       = %00010000;
  InexactMask          = %00001000;

{$ifndef aix}

const
  FP_RND_RZ = 1;
  FP_RND_RN = 0;
  FP_RND_RP = 2;
  FP_RND_RM = 3;
  FP_RND_MASK = 3;

  { "exception happened" flags }
  ExceptionsPendingMask = %11111111111111100000011100000000;

procedure fpc_clear_fpu_exceptions;
begin
  asm
    { clear all "exception happened" flags we care about}
    mtfsfi 0,0
    mtfsfi 1,0
    mtfsfi 2,0
    mtfsfi 3,0
    mtfsb0 21
    mtfsb0 22
    mtfsb0 23
  end;
end;


function fpc_get_ppc_fpscr: TNativeFPUControlWord;
assembler;
var
  temp: record a,b:longint; end;
asm
  mffs f0
  stfd f0,temp
{$ifdef FPC_BIG_ENDIAN}
  lwz  r3,temp.b
{$else}
  lwz  r3,temp.a
{$endif}
end;

procedure fpc_set_ppc_fpsrc(cw: TNativeFPUControlWord);
var
  cwtemp: qword;
begin
  cwtemp:=cw;
  asm
    lfd f0, cwtemp
    mtfsf 255, f0
  end
end;
{$else aix}
const
  FP_RND_RZ = 0;
  FP_RND_RN = 1;
  FP_RND_RP = 2;
  FP_RND_RM = 3;

  FP_TRAP_SYNC         =  1;       { precise trapping on }
  FP_TRAP_OFF          =  0;       { trapping off        }
  FP_TRAP_QUERY        =  2;       { query trapping mode }
  FP_TRAP_IMP          =  3;       { non-recoverable imprecise trapping on }
  FP_TRAP_IMP_REC      =  4;       { recoverable imprecise trapping on }
  FP_TRAP_FASTMODE     =  128;     { select fastest available mode }
  FP_TRAP_ERROR        = -1;       { error condition }
  FP_TRAP_UNIMPL       = -2;       { requested mode not available }

function fp_is_enabled(Mask: DWord): boolean;cdecl;external;
procedure fp_enable(Mask: DWord);cdecl;external;
function feclearexcept(Mask: DWord):DWord;cdecl;external;
procedure fp_disable(Mask: DWord);cdecl;external;
function fp_read_rnd: word;cdecl;external;
function fp_swap_rnd(RoundMode: word): word;cdecl;external;
function fp_trap(flag: longint): longint;cdecl; external;

procedure fpc_clear_fpu_exceptions;
begin
  feclearexcept(InvalidOperationMask or OverflowMask or UnderflowMask or ZeroDivideMask or InexactMask);
end;


function fpc_get_ppc_fpscr: TNativeFPUControlWord;
begin
  result.rndmode:=fp_read_rnd;
  result.exceptionmask:=0;
  if fp_is_enabled(InvalidOperationMask) then
    result.exceptionmask:=result.exceptionmask or InvalidOperationMask;
  if fp_is_enabled(OverflowMask) then
    result.exceptionmask:=result.exceptionmask or OverflowMask;
  if fp_is_enabled(UnderflowMask) then
    result.exceptionmask:=result.exceptionmask or UnderflowMask;
  if fp_is_enabled(InvalidOperationMask) then
    result.exceptionmask:=result.exceptionmask or ZeroDivideMask;
  if fp_is_enabled(InexactMask) then
    result.exceptionmask:=result.exceptionmask or InexactMask;
end;


procedure fpc_set_ppc_fpsrc(cw: TNativeFPUControlWord);
var
  enablemask, disablemask: dword;
begin
  fp_swap_rnd(cw.rndmode);
  enablemask:=0;
  disablemask:=0;
  { this inverts the "mask" functionality, but that's because it's how the
    native PPC FPU control register works: the bits that are 1 enable the
    exceptions, 0 disable them. This makes sure that we can use
    SetNativeFPUControlWord in the same way regardless of what the underlying
    implementation is }
  if (cw.exceptionmask and InvalidOperationMask)<>0 then
    enablemask:=enablemask or InvalidOperationMask
  else
    disablemask:=disablemask or InvalidOperationMask;
  if (cw.exceptionmask and OverflowMask)<>0 then
    enablemask:=enablemask or OverflowMask
  else
    disablemask:=disablemask or OverflowMask;
  if (cw.exceptionmask and UnderflowMask)<>0 then
    enablemask:=enablemask or UnderflowMask
  else
    disablemask:=disablemask or UnderflowMask;
  if (cw.exceptionmask and ZeroDivideMask)<>0 then
    enablemask:=enablemask or ZeroDivideMask
  else
    disablemask:=disablemask or ZeroDivideMask;
  if (cw.exceptionmask and InexactMask)<>0 then
    enablemask:=enablemask or InexactMask
  else
    disablemask:=disablemask or InexactMask;
  fp_enable(enablemask);
  fp_disable(disablemask);
end;
{$endif}


function GetNativeFPUControlWord: TNativeFPUControlWord; {$if defined(SYSTEMINLINE)}inline;{$endif}
  begin
    result:=fpc_get_ppc_fpscr;
  end;


{ sets the fpscr and the softfloat state (powerpc might use softfloat code) of the
  current thread to cw }
procedure setfpustate(const cw: TNativeFPUControlWord);
const
{$ifndef aix}
  bits2rm: array[0..3] of TFPURoundingMode = (rmNearest,rmTruncate,rmUp,rmDown);
{$else aix}
  bits2rm: array[0..3] of TFPURoundingMode = (rmTruncate,rmNearest,rmUp,rmDown);
{$endif aix}
var
  enabled: dword;
  mask: TFPUExceptionMask;
begin
  fpc_set_ppc_fpsrc(cw);
{$ifndef aix}
  enabled:=cw;
  softfloat_rounding_mode:=bits2rm[cw and 3];
{$else aix}
  enabled:=cw.exceptionmask;
  softfloat_rounding_mode:=bits2rm[cw.rndmode and 3];
{$endif aix}
  { there is no denormal exception }
  mask:=[exDenormalized];
  if (enabled and InvalidOperationMask)=0 then
    include(mask,exInvalidOp);
  if (enabled and ZeroDivideMask)=0 then
    include(mask,exZeroDivide);
  if (enabled and OverflowMask)=0 then
    include(mask,exOverflow);
  if (enabled and UnderflowMask)=0 then
    include(mask,exUnderflow);
  if (enabled and InexactMask)=0 then
    include(mask,exPrecision);
  softfloat_exception_mask:=mask;
end;


{ like on x86, the last control word set becomes the default for new threads }
procedure SetNativeFPUControlWord(const cw: TNativeFPUControlWord);
  begin
    setfpustate(cw);
{$ifndef aix}
    DefaultFPUControlWord:=cw and not(ExceptionsPendingMask);
{$else aix}
    DefaultFPUControlWord:=cw;
{$endif aix}
  end;


{$define FPC_SYSTEM_HAS_FPC_CPUINIT}
procedure fpc_cpuinit;
begin
  DefaultFPUControlWord:=GetNativeFPUControlWord;
{$ifndef aix}
  DefaultFPUControlWord:=DefaultFPUControlWord and not(ExceptionsPendingMask);
{$endif aix}
{$ifdef FPC_HAS_FEATURE_DYNLIBS}
  { don't let libraries influence the FPU cw set by the host program }
  if not(IsLibrary) then
{$endif FPC_HAS_FEATURE_DYNLIBS}
    begin
{$ifndef aix}
      { round to nearest, enable invalid operation and division by zero exceptions }
      DefaultFPUControlWord:=(DefaultFPUControlWord and not(OverflowMask or UnderflowMask or InexactMask or FP_RND_MASK)) or
        InvalidOperationMask or ZeroDivideMask or FP_RND_RN;
{$else aix}
      { round to nearest, enable invalid operation, division by zero and overflow exceptions }
      DefaultFPUControlWord.rndmode:=FP_RND_RN;
      DefaultFPUControlWord.exceptionmask:=InvalidOperationMask or ZeroDivideMask or OverflowMask;
{$endif aix}
    end;
  SysInitFPU;
end;


{ initializes the FPU of the current thread with the default control word }
{$define FPC_SYSTEM_HAS_SYSINITFPU}
procedure SysInitFPU;
begin
  softfloat_exception_flags:=[];
  fpc_clear_fpu_exceptions;
{$ifdef aix}
  { enable floating point exception traps }
  if DefaultFPUControlWord.exceptionmask<>0 then
    if fp_trap(FP_TRAP_SYNC)<0 then
      fp_trap(FP_TRAP_IMP_REC);
{$endif aix}
  setfpustate(DefaultFPUControlWord);
end;


{ only clears the exception flags: it is called by float_raise, also for masked
  exceptions, so it must not change the exception mask of the current thread }
{$define FPC_SYSTEM_HAS_SYSRESETFPU}
procedure SysResetFPU;
begin
  softfloat_exception_flags:=[];
  fpc_clear_fpu_exceptions;
end;
{$endif NOT FPU_NONE}
