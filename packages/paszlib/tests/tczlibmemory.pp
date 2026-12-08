{ %norun }
{ deflateInit, deflateCopy and inflateInit when one of their allocations fails, with the
  memory manager returning nil or raising EOutOfMemory }
unit TCZlibMemory;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fpcunit, testregistry, zbase, zdeflate, zinflate;

type
  TFailMode = (fmNil, fmRaise);
  TRoutine = (rDeflateInit, rDeflateCopy, rInflateInit);
  TPackBuf = array[0..4095] of Byte;

  { TTestZlibMemory }

  TTestZlibMemory = class(TTestCase)
  private
    procedure Arm(aFailAt: LongInt; aMode: TFailMode);
    procedure Disarm;
    procedure CheckSourceUsable(var aSource: z_stream; var aOut: TPackBuf; const aPrefix: String);
    function RunCase(aRoutine: TRoutine; aMode: TFailMode; aFailAt: LongInt): Boolean;
    procedure CheckRoutine(aRoutine: TRoutine; aMode: TFailMode);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Refuses each allocation of deflateInit in turn, answering nil.
    procedure TestDeflateInitNil;
    // Refuses each allocation of deflateInit in turn, raising EOutOfMemory.
    procedure TestDeflateInitRaise;
    // Refuses each allocation of deflateCopy in turn, answering nil.
    procedure TestDeflateCopyNil;
    // Refuses each allocation of deflateCopy in turn, raising EOutOfMemory.
    procedure TestDeflateCopyRaise;
    // Refuses each allocation of inflateInit in turn, answering nil.
    procedure TestInflateInitNil;
    // Refuses each allocation of inflateInit in turn, raising EOutOfMemory.
    procedure TestInflateInitRaise;
    // Copies a deflate stream onto itself.
    procedure TestDeflateCopyOntoItself;
  end;

implementation

const
  cMaxLive = 64;
  cMaxRequests = 16;
  cHalfSize = 600;
  cModeName: array[TFailMode] of String = ('nil', 'raise');
  cRoutineName: array[TRoutine] of String = ('deflateInit', 'deflateCopy', 'inflateInit');
  // A state the caller left in the stream, never dereferenced.
  cSentinel = pInternal_state(PtrUInt($5A5A5A50));

var
  OldMM, TestMM: TMemoryManager;
  Armed: Boolean;
  FailAt, Requests: LongInt;
  FailMode: TFailMode;
  Live: array[0..cMaxLive-1] of Pointer;
  LiveCount: LongInt;
  Overflow: Boolean;
  ForeignFrees: LongInt;
  Plain: array[0..2*cHalfSize-1] of Byte;


// Record aPtr as allocated while armed
procedure Track(aPtr: Pointer);

begin
  if LiveCount<cMaxLive then
    begin
    Live[LiveCount]:=aPtr;
    Inc(LiveCount);
    end
  else
    Overflow:=True;
end;


// Remove aPtr from the allocated blocks; False when it is not one of them
function Untrack(aPtr: Pointer): Boolean;

var
  lI: LongInt;

begin
  Result:=True;
  for lI:=0 to LiveCount-1 do
    if Live[lI]=aPtr then
      begin
      Live[lI]:=Live[LiveCount-1];
      Dec(LiveCount);
      Exit;
      end;
  Result:=False;
end;


// True for a free, while armed, of a block not allocated while armed; such a free is counted and skipped
function ForeignFree(aPtr: Pointer): Boolean;

begin
  Result:=Armed and Assigned(aPtr) and not Untrack(aPtr);
  if Result then
    Inc(ForeignFrees);
end;


// True when this request is the one to refuse
function Refuse: Boolean;

begin
  Result:=False;
  if Armed then
    begin
    Result:=Requests=FailAt;
    Inc(Requests);
    end;
end;


// GetMem of the test memory manager
function TestGetMem(aSize: PtrUInt): Pointer;

begin
  if Refuse then
    begin
    if FailMode=fmRaise then
      OutOfMemoryError;
    Exit(nil);
    end;
  Result:=OldMM.GetMem(aSize);
  if Armed and Assigned(Result) then
    Track(Result);
end;


// AllocMem of the test memory manager
function TestAllocMem(aSize: PtrUInt): Pointer;

begin
  if Refuse then
    begin
    if FailMode=fmRaise then
      OutOfMemoryError;
    Exit(nil);
    end;
  Result:=OldMM.AllocMem(aSize);
  if Armed and Assigned(Result) then
    Track(Result);
end;


// FreeMem of the test memory manager
function TestFreeMem(aPtr: Pointer): PtrUInt;

begin
  if ForeignFree(aPtr) then
    Exit(0);
  Result:=OldMM.FreeMem(aPtr);
end;


// FreeMemSize of the test memory manager
function TestFreeMemSize(aPtr: Pointer; aSize: PtrUInt): PtrUInt;

begin
  if ForeignFree(aPtr) then
    Exit(0);
  Result:=OldMM.FreeMemSize(aPtr,aSize);
end;


// ReAllocMem of the test memory manager
function TestReAllocMem(var aPtr: Pointer; aSize: PtrUInt): Pointer;

var
  lOld: Pointer;

begin
  lOld:=aPtr;
  Result:=OldMM.ReAllocMem(aPtr,aSize);
  if Armed then
    begin
    Untrack(lOld);
    if Assigned(Result) then
      Track(Result);
    end;
end;


// True when aStream compresses the whole of Plain
function CompressWorks(var aStream: z_stream): Boolean;

var
  lScratch: TPackBuf;

begin
  aStream.next_in:=@Plain[0];
  aStream.avail_in:=SizeOf(Plain);
  aStream.next_out:=@lScratch[0];
  aStream.avail_out:=SizeOf(lScratch);
  Result:=deflate(aStream,Z_FINISH)=Z_STREAM_END;
end;


// Start a deflate stream that has compressed the first half of Plain without finishing
function StartSource(var aStream: z_stream; var aOut: TPackBuf): Boolean;

begin
  FillChar(aStream,SizeOf(aStream),0);
  Result:=False;
  if deflateInit(aStream,Z_DEFAULT_COMPRESSION)<>Z_OK then
    Exit;
  aStream.next_in:=@Plain[0];
  aStream.avail_in:=cHalfSize;
  aStream.next_out:=@aOut[0];
  aStream.avail_out:=SizeOf(aOut);
  Result:=(deflate(aStream,Z_NO_FLUSH)=Z_OK) and (aStream.avail_in=0);
end;


// Compress the second half of Plain and finish; True when aOut then inflates to the whole of Plain
function FinishAndVerify(var aStream: z_stream; var aOut: TPackBuf): Boolean;

var
  lInflate: z_stream;
  lBack: array[0..2*cHalfSize-1] of Byte;
  lProduced: PtrUInt;

begin
  Result:=False;
  aStream.next_in:=@Plain[cHalfSize];
  aStream.avail_in:=cHalfSize;
  aStream.next_out:=@aOut[aStream.total_out];
  aStream.avail_out:=SizeOf(aOut)-aStream.total_out;
  if deflate(aStream,Z_FINISH)<>Z_STREAM_END then
    Exit;
  lProduced:=aStream.total_out;
  FillChar(lInflate,SizeOf(lInflate),0);
  if inflateInit(lInflate)<>Z_OK then
    Exit;
  lInflate.next_in:=@aOut[0];
  lInflate.avail_in:=lProduced;
  lInflate.next_out:=@lBack[0];
  lInflate.avail_out:=SizeOf(lBack);
  Result:=(inflate(lInflate,Z_FINISH)=Z_STREAM_END) and (lInflate.total_out=SizeOf(lBack))
    and CompareMem(@lBack[0],@Plain[0],SizeOf(lBack));
  inflateEnd(lInflate);
end;


procedure TTestZlibMemory.SetUp;

var
  lI: Integer;

begin
  for lI:=0 to High(Plain) do
    Plain[lI]:=Byte((lI*7) xor (lI shr 3));
  Armed:=False;
  GetMemoryManager(OldMM);
  TestMM:=OldMM;
  TestMM.GetMem:=@TestGetMem;
  TestMM.AllocMem:=@TestAllocMem;
  TestMM.FreeMem:=@TestFreeMem;
  TestMM.FreeMemSize:=@TestFreeMemSize;
  TestMM.ReAllocMem:=@TestReAllocMem;
  SetMemoryManager(TestMM);
end;


procedure TTestZlibMemory.TearDown;

begin
  Armed:=False;
  SetMemoryManager(OldMM);
end;


procedure TTestZlibMemory.Arm(aFailAt: LongInt; aMode: TFailMode);

begin
  FailMode:=aMode;
  FailAt:=aFailAt;
  Requests:=0;
  LiveCount:=0;
  Overflow:=False;
  ForeignFrees:=0;
  Armed:=True;
end;


procedure TTestZlibMemory.Disarm;

begin
  Armed:=False;
end;


procedure TTestZlibMemory.CheckSourceUsable(var aSource: z_stream; var aOut: TPackBuf; const aPrefix: String);

begin
  AssertTrue(aPrefix+'the source finishes a stream that inflates to its input',FinishAndVerify(aSource,aOut));
  AssertEquals(aPrefix+'the source ends cleanly',Z_OK,deflateEnd(aSource));
end;


function TTestZlibMemory.RunCase(aRoutine: TRoutine; aMode: TFailMode; aFailAt: LongInt): Boolean;

var
  lSrc, lDest: z_stream;
  lSrcOut, lCopyOut: TPackBuf;
  lRC: Integer;
  lRaisedType: TClass;
  lRaisedClass, lTag: String;

begin
  lTag:=cRoutineName[aRoutine]+' '+cModeName[aMode]+' #'+IntToStr(aFailAt)+': ';
  FillChar(lSrc,SizeOf(lSrc),0);
  FillChar(lDest,SizeOf(lDest),0);
  lDest.state:=cSentinel;
  if aRoutine=rDeflateCopy then
    AssertTrue(lTag+'the source stream is made',StartSource(lSrc,lSrcOut));
  lRC:=Z_OK;
  lRaisedType:=nil;
  Arm(aFailAt,aMode);
  try
    case aRoutine of
      rDeflateInit:
        lRC:=deflateInit(lDest,Z_DEFAULT_COMPRESSION);
      rDeflateCopy:
        lRC:=deflateCopy(@lDest,@lSrc);
      rInflateInit:
        lRC:=inflateInit(lDest);
    end;
  except
    // Nothing here may allocate: the manager is still counting.
    on E: Exception do
      lRaisedType:=E.ClassType;
  end;
  Disarm;
  if lRaisedType=nil then
    lRaisedClass:=''
  else
    lRaisedClass:=lRaisedType.ClassName;
  AssertEquals(lTag+'blocks freed that it did not allocate',0,ForeignFrees);
  Result:=Requests<=aFailAt;
  if Result then
    begin
    AssertEquals(lTag+'unrefused call result',Z_OK,lRC);
    AssertEquals(lTag+'unrefused call exception','',lRaisedClass);
    case aRoutine of
      rInflateInit:
        inflateEnd(lDest);
      rDeflateCopy:
        begin
        lCopyOut:=lSrcOut;
        AssertTrue(lTag+'the copy finishes a stream that inflates to the input',FinishAndVerify(lDest,lCopyOut));
        deflateEnd(lDest);
        end;
    else
      AssertTrue(lTag+'the new stream compresses',CompressWorks(lDest));
      deflateEnd(lDest);
    end;
    end
  else
    begin
    if aMode=fmNil then
      begin
      AssertEquals(lTag+'exception','',lRaisedClass);
      AssertEquals(lTag+'result',Z_MEM_ERROR,lRC);
      end
    else
      AssertEquals(lTag+'exception','EOutOfMemory',lRaisedClass);
    AssertFalse(lTag+'more live blocks than tracked',Overflow);
    AssertEquals(lTag+'blocks left allocated',0,LiveCount);
    AssertTrue(lTag+'the stream kept the state it was given',lDest.state<>cSentinel);
    AssertNull(lTag+'the stream still has a state',lDest.state);
    end;
  if aRoutine=rDeflateCopy then
    CheckSourceUsable(lSrc,lSrcOut,lTag);
end;


procedure TTestZlibMemory.CheckRoutine(aRoutine: TRoutine; aMode: TFailMode);

var
  lRefused: LongInt;

begin
  lRefused:=0;
  while not RunCase(aRoutine,aMode,lRefused) do
    begin
    Inc(lRefused);
    if lRefused>cMaxRequests then
      Fail(cRoutineName[aRoutine]+' '+cModeName[aMode]+': never completed');
    end;
  AssertTrue('At least one request refused',lRefused>0);
end;


procedure TTestZlibMemory.TestDeflateInitNil;

begin
  CheckRoutine(rDeflateInit,fmNil);
end;


procedure TTestZlibMemory.TestDeflateInitRaise;

begin
  CheckRoutine(rDeflateInit,fmRaise);
end;


procedure TTestZlibMemory.TestDeflateCopyNil;

begin
  CheckRoutine(rDeflateCopy,fmNil);
end;


procedure TTestZlibMemory.TestDeflateCopyRaise;

begin
  CheckRoutine(rDeflateCopy,fmRaise);
end;


procedure TTestZlibMemory.TestInflateInitNil;

begin
  CheckRoutine(rInflateInit,fmNil);
end;


procedure TTestZlibMemory.TestInflateInitRaise;

begin
  CheckRoutine(rInflateInit,fmRaise);
end;


procedure TTestZlibMemory.TestDeflateCopyOntoItself;

var
  lSrc: z_stream;
  lSrcOut: TPackBuf;
  lRC: Integer;

begin
  AssertTrue('The source stream is made',StartSource(lSrc,lSrcOut));
  Arm(-1,fmNil);
  lRC:=deflateCopy(@lSrc,@lSrc);
  Disarm;
  AssertEquals('Blocks freed that it did not allocate',0,ForeignFrees);
  AssertEquals('Result',Z_OK,lRC);
  AssertEquals('Requests',0,Requests);
  AssertEquals('Blocks left',0,LiveCount);
  CheckSourceUsable(lSrc,lSrcOut,'');
end;


initialization
  RegisterTest(TTestZlibMemory);
end.
