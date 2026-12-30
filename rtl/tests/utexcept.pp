{ Tests of exception classes, exception messages and signal hooks. }
unit utexcept;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}UnixApi.Base, {$ENDIF}System.SysUtils, System.SysConst, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}BaseUnix, {$ENDIF}SysUtils, SysConst, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

type
  TTextFunc = function(const aText : String) : String;

  ETestError = class(Exception);
  ENoMemory = class(Exception);

  ECounted = class(Exception)
  public
    destructor Destroy; override;
  end;

var
  gDestroyed, gStackInfoCalls, gCleanUps: LongInt;
  gStackInfoObject: TObject;
  gStackInfoAddr: CodePointer;
  gOldManager : TMemoryManager;
  gCalls : Integer;
  gBlocks : Integer;
  gFailAt : Integer;
  gShown : ShortString;

destructor ECounted.Destroy;

begin
  Inc(gDestroyed);
  inherited Destroy;
end;


// Returns a new string as stack information for the exception in aInfo
function TestStackInfo(aInfo: PExceptObject): Pointer;

var
  lInfo: PString;

begin
  Inc(gStackInfoCalls);
  gStackInfoObject:=aInfo^.FObject;
  gStackInfoAddr:=aInfo^.Addr;
  New(lInfo);
  lInfo^:='trace of '+aInfo^.FObject.ClassName;
  Result:=lInfo;
end;


// Returns the string stored by TestStackInfo
function TestStackInfoString(aStackInfo: Pointer): string;

begin
  if aStackInfo=nil then
    Result:=''
  else
    Result:=PString(aStackInfo)^;
end;


// Frees the string stored by TestStackInfo
procedure TestCleanUp(aStackInfo: Pointer);

begin
  Inc(gCleanUps);
  Dispose(PString(aStackInfo));
end;


// Raises ECounted('inner') and wraps it in ECounted('outer') with RaiseOuterException
procedure RaiseChained;

begin
  try
    raise ECounted.Create('inner');
  except
    Exception.RaiseOuterException(ECounted.Create('outer'));
  end;
end;


// Wraps RaiseChained in a third exception with ThrowOuterException
procedure RaiseChainedTwice;

begin
  try
    RaiseChained;
  except
    Exception.ThrowOuterException(ECounted.Create('top'));
  end;
end;


// Divides by a zero that the compiler cannot see
function Divide(aValue, aBy: Integer): Integer;

begin
  Result:=aValue div aBy;
end;


procedure TestInnerException;

var
  lCaught : Boolean;

begin
  gDestroyed:=0;
  lCaught:=False;
  try
    RaiseChained;
  except
    on E: ECounted do
      begin
      lCaught:=True;
      AssertTrue('outer exception is caught',E.Message='outer');
      AssertTrue('InnerException is set',Assigned(E.InnerException));
      AssertTrue('InnerException is the handled exception',E.InnerException.Message='inner');
      AssertTrue('BaseException is the inner exception',E.BaseException=E.InnerException);
      AssertTrue('inner exception has no InnerException',E.InnerException.InnerException=nil);
      AssertTrue('ToString lists the chain',E.ToString='ECounted: outer'+sLineBreak+'ECounted: inner');
      AssertTrue('inner exception is not freed while the outer one lives',gDestroyed=0);
      end;
  end;
  AssertTrue('RaiseOuterException raises',lCaught);
  AssertTrue('outer and inner exception are freed once',gDestroyed=2);

  gDestroyed:=0;
  try
    RaiseChainedTwice;
  except
    on E: ECounted do
      begin
      AssertTrue('top exception is caught',E.Message='top');
      AssertTrue('second level',E.InnerException.Message='outer');
      AssertTrue('BaseException walks the chain',E.BaseException.Message='inner');
      end;
  end;
  AssertTrue('all three exceptions are freed once',gDestroyed=3);

  gDestroyed:=0;
  try
    Exception.RaiseOuterException(ECounted.Create('alone'));
  except
    on E: ECounted do
      begin
      AssertTrue('no InnerException outside an except block',E.InnerException=nil);
      AssertTrue('BaseException is the exception itself',E.BaseException=E);
      AssertTrue('ToString without inner exception',E.ToString='ECounted: alone');
      end;
  end;
  AssertTrue('exception without inner is freed once',gDestroyed=1);

  try
    try
      raise ECounted.Create('first');
    except
      raise ECounted.Create('second');
    end;
  except
    on E: ECounted do
      AssertTrue('plain raise in an except block sets no InnerException',E.InnerException=nil);
  end;
end;


procedure TestStackInfoHooks;

var
  lZero : Integer;

begin
  Exception.GetExceptionStackInfoProc:=@TestStackInfo;
  Exception.GetStackInfoStringProc:=@TestStackInfoString;
  Exception.CleanUpStackInfoProc:=@TestCleanUp;
  try
    gStackInfoCalls:=0;
    gCleanUps:=0;
    try
      raise ECounted.Create('hooked');
    except
      on E: ECounted do
        begin
        AssertTrue('GetExceptionStackInfoProc called once on raise',gStackInfoCalls=1);
        AssertTrue('GetExceptionStackInfoProc receives the raised object',gStackInfoObject=E);
        AssertTrue('GetExceptionStackInfoProc receives the raise address',gStackInfoAddr<>nil);
        AssertTrue('StackInfo is set',E.StackInfo<>nil);
        AssertTrue('StackTrace uses GetStackInfoStringProc',E.StackTrace='trace of ECounted');
        end;
    end;
    AssertTrue('CleanUpStackInfoProc called once on destruction',gCleanUps=1);

    gStackInfoCalls:=0;
    gCleanUps:=0;
    try
      RaiseChained;
    except
      on E: ECounted do
        begin
        AssertTrue('both exceptions of the chain get stack information',gStackInfoCalls=2);
        AssertTrue('inner exception keeps its stack information',E.InnerException.StackTrace='trace of ECounted');
        end;
    end;
    AssertTrue('stack information of the chain is cleaned up',gCleanUps=2);

    gStackInfoCalls:=0;
    gCleanUps:=0;
    lZero:=0;
    try
      Divide(1,lZero);
    except
      on E: EDivByZero do
        begin
        AssertTrue('runtime error exception gets stack information',gStackInfoCalls=1);
        AssertTrue('stack information is for the runtime error exception',gStackInfoObject=E);
        end;
    end;
    AssertTrue('stack information of the runtime error exception is cleaned up',gCleanUps=1);
  finally
    Exception.GetExceptionStackInfoProc:=nil;
    Exception.GetStackInfoStringProc:=nil;
    Exception.CleanUpStackInfoProc:=nil;
  end;
  try
    raise ECounted.Create('unhooked');
  except
    on E: ECounted do
      begin
      AssertTrue('no StackInfo without hook',E.StackInfo=nil);
      AssertTrue('empty StackTrace without hook',E.StackTrace='');
      end;
  end;
end;


// Memory manager function that counts the calls
function CountGetMem(aSize: PtrUInt): Pointer;

begin
  Inc(gCalls);
  Result:=gOldManager.GetMem(aSize);
end;


// Memory manager function that counts the calls
function CountFreeMem(aBlock: Pointer): PtrUInt;

begin
  Inc(gCalls);
  Result:=gOldManager.FreeMem(aBlock);
end;


// Memory manager function that counts the calls
function CountFreeMemSize(aBlock: Pointer; aSize: PtrUInt): PtrUInt;

begin
  Inc(gCalls);
  Result:=gOldManager.FreeMemSize(aBlock,aSize);
end;


// Memory manager function that counts the calls
function CountAllocMem(aSize: PtrUInt): Pointer;

begin
  Inc(gCalls);
  Result:=gOldManager.AllocMem(aSize);
end;


// Memory manager function that counts the calls
function CountReAllocMem(var aBlock: Pointer; aSize: PtrUInt): Pointer;

begin
  Inc(gCalls);
  Result:=gOldManager.ReAllocMem(aBlock,aSize);
end;


// Starts counting heap calls
procedure StartCounting;

var
  lManager : TMemoryManager;

begin
  GetMemoryManager(gOldManager);
  lManager:=gOldManager;
  lManager.GetMem:=@CountGetMem;
  lManager.FreeMem:=@CountFreeMem;
  lManager.FreeMemSize:=@CountFreeMemSize;
  lManager.AllocMem:=@CountAllocMem;
  lManager.ReAllocMem:=@CountReAllocMem;
  gCalls:=0;
  SetMemoryManager(lManager);
end;


// Stores the message passed to OnShowException
procedure StoreShown(aMsg : ShortString);

begin
  gShown:=aMsg;
end;


// Checks ExceptionErrorMessage for aObj with buffer size aSize
procedure CheckMessage(aObj : TObject; aSize : Integer; const aExpected : String);

var
  lBuf : Array[0..511] of AnsiChar;
  lLen : Integer;
  lActual : AnsiString;

begin
  FillChar(lBuf,SizeOf(lBuf),'#');
  StartCounting;
  lLen:=ExceptionErrorMessage(aObj,Pointer($1234),@lBuf[0],aSize);
  SetMemoryManager(gOldManager);
  AssertEquals('Heap calls for size '+IntToStr(aSize),0,gCalls);
  SetString(lActual,PAnsiChar(@lBuf[0]),lLen);
  AssertEquals('Message for size '+IntToStr(aSize),aExpected,String(lActual));
  AssertTrue('Nothing written after the message',lBuf[lLen]='#');
end;


procedure TestErrorMessage;

var
  lExc,lDot : Exception;
  lObj : TObject;
  lFull,lPlain,lDotted : String;
  lConsole : Boolean;

begin
  lExc:=ETestError.Create('Something failed');
  lDot:=ETestError.Create('Ends with a dot.');
  lObj:=TObject.Create;
  lFull:=Format(SExceptionErrorMessage,[Pointer($1234),'ETestError'])+':'#10'Something failed.';
  lPlain:=Format(SExceptionErrorMessage,[Pointer($1234),'TObject'])+'.';
  lDotted:=Format(SExceptionErrorMessage,[Pointer($1234),'ETestError'])+':'#10'Ends with a dot.';

  try
    CheckMessage(lExc,512,lFull);
    CheckMessage(lObj,512,lPlain);
    CheckMessage(lDot,512,lDotted);
    CheckMessage(lExc,10,Copy(lFull,1,10));
    CheckMessage(lExc,0,'');
    lConsole:=IsConsole;
    IsConsole:=False;
    OnShowException:=@StoreShown;
    gShown:='';
    StartCounting;
    ShowException(lExc,Pointer($1234));
    SetMemoryManager(gOldManager);
    OnShowException:=nil;
    IsConsole:=lConsole;
    AssertEquals('Heap calls of ShowException',0,gCalls);
    AssertEquals('Message of ShowException',lFull,String(gShown));
  finally
    lExc.Free;
    lDot.Free;
    lObj.Free;
  end;
end;


{$IFNDEF CPUJVM}
// Raises an exception in the allocation chosen by gFailAt
procedure CountAllocation;

begin
  if gFailAt=0 then
    exit;
  Dec(gFailAt);
  if gFailAt=0 then
    raise ENoMemory.Create('no memory');
end;


// Memory manager function that counts the blocks
function FailGetMem(aSize: PtrUInt): Pointer;

begin
  CountAllocation;
  Result:=gOldManager.GetMem(aSize);
  Inc(gBlocks);
end;


// Memory manager function that counts the blocks
function FailAllocMem(aSize: PtrUInt): Pointer;

begin
  CountAllocation;
  Result:=gOldManager.AllocMem(aSize);
  Inc(gBlocks);
end;


// Memory manager function that counts the blocks
function FailFreeMem(aBlock: Pointer): PtrUInt;

begin
  if aBlock<>nil then
    Dec(gBlocks);
  Result:=gOldManager.FreeMem(aBlock);
end;


// Memory manager function that counts the blocks
function FailFreeMemSize(aBlock: Pointer; aSize: PtrUInt): PtrUInt;

begin
  if aBlock<>nil then
    Dec(gBlocks);
  Result:=gOldManager.FreeMemSize(aBlock,aSize);
end;


// Memory manager function that counts the blocks
function FailReAllocMem(var aBlock: Pointer; aSize: PtrUInt): Pointer;

begin
  CountAllocation;
  if aBlock=nil then
    Inc(gBlocks);
  if aSize=0 then
    Dec(gBlocks);
  Result:=gOldManager.ReAllocMem(aBlock,aSize);
end;


// Lets every allocation of aFunc fail in turn, and checks that all memory is released
procedure CheckLeaks(const aName : String; aFunc : TTextFunc; const aText : String);

var
  lManager : TMemoryManager;
  lNr,lLost : Integer;
  lDone : Boolean;

begin
  aFunc(aText);
  GetMemoryManager(gOldManager);
  lManager:=gOldManager;
  lManager.GetMem:=@FailGetMem;
  lManager.AllocMem:=@FailAllocMem;
  lManager.FreeMem:=@FailFreeMem;
  lManager.FreeMemSize:=@FailFreeMemSize;
  lManager.ReAllocMem:=@FailReAllocMem;
  lNr:=0;
  lLost:=0;
  SetMemoryManager(lManager);
  try
    repeat
      Inc(lNr);
      lDone:=False;
      gBlocks:=0;
      gFailAt:=lNr;
      try
        aFunc(aText);
        lDone:=gFailAt>0;
      except
        on ENoMemory do
          ;
      end;
      gFailAt:=0;
      if gBlocks<>0 then
        Inc(lLost);
    until lDone or (lNr=100);
  finally
    SetMemoryManager(gOldManager);
  end;
  AssertTrue(aName+': allocations failed',lDone and (lNr>1));
  AssertEquals(aName+': failed allocations that leave blocks',0,lLost);
end;


procedure TestCaseLeaks;

var
  lText : String;

begin
  lText:='a text with '+IntToStr(ParamCount)+' parameters';
  CheckLeaks('AnsiUpperCase',@AnsiUpperCase,lText);
  CheckLeaks('AnsiLowerCase',@AnsiLowerCase,lText);
end;
{$ENDIF CPUJVM}


{$IFDEF UNIX}
// Checks the state of signal aRtlSig
procedure CheckSignal(const aName : String; aRtlSig : Integer; aExpected : TSignalState);

begin
  AssertEquals('State of signal '+IntToStr(aRtlSig)+' '+aName,Ord(aExpected),Ord(InquireSignal(aRtlSig)));
end;


// Returns True if the default action of the system is set for aSig
function IsDefault(aSig : cint) : Boolean;

var
  lAct : SigActionRec;

begin
  fpsigaction(aSig,nil,@lAct);
  Result:=Pointer(lAct.sa_handler)=Pointer(SIG_DFL);
end;


// Hooks, unhooks and abandons a signal
procedure CheckHooks(aRtlSig : Integer; aSig : cint);

begin
  fpsignal(aSig,SignalHandler(SIG_DFL));
  try
    CheckSignal('at the start',aRtlSig,ssNotHooked);
    HookSignal(aRtlSig);
    CheckSignal('after HookSignal',aRtlSig,ssHooked);
    UnhookSignal(aRtlSig);
    CheckSignal('after UnhookSignal',aRtlSig,ssNotHooked);
    AssertTrue('Default action after UnhookSignal',IsDefault(aSig));
    HookSignal(aRtlSig);
    AbandonSignalHandler(aRtlSig);
    CheckSignal('after AbandonSignalHandler',aRtlSig,ssNotHooked);
    UnhookSignal(aRtlSig);
    AssertFalse('No default action after AbandonSignalHandler and UnhookSignal',IsDefault(aSig));
  finally
    fpsignal(aSig,SignalHandler(SIG_DFL));
  end;
end;


procedure TestSignalHooks;

begin
  CheckHooks(RTL_SIGINT,SIGINT);
  CheckHooks(RTL_SIGQUIT,SIGQUIT);
end;
{$ENDIF UNIX}


begin
  SysUtilsTest('InnerException',@TestInnerException);
  SysUtilsTest('ExceptionStackInfo',@TestStackInfoHooks);
  SysUtilsTest('ExceptionErrorMessage',@TestErrorMessage);
{$IFNDEF CPUJVM}
  SysUtilsTest('AnsiCaseLeaks',@TestCaseLeaks);
{$ENDIF}
{$IFDEF UNIX}
  SysUtilsTest('SignalHooks',@TestSignalHooks);
{$ENDIF}
end.
