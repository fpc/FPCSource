{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by the Free Pascal development team.

    functions for heap management in the data segment

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{****************************************************************************}
{ Do not use standard memory manager }
{ $define HAS_MEMORYMANAGER}

{$if not defined(FPC_NO_DEFAULT_HEAP) and not defined(HAS_MEMORYMANAGER)}
function SysTryGetMem(size:ptruint):pointer; forward;
{$endif}

{ Memory manager }
const
  MemoryManager: TMemoryManager = (
    NeedLock: false;  // Obsolete
    GetMem: {$ifndef FPC_NO_DEFAULT_HEAP}@SysGetMem{$else}nil{$endif};
    FreeMem: {$ifndef FPC_NO_DEFAULT_HEAP}@SysFreeMem{$else}nil{$endif};
    FreeMemSize: {$ifndef FPC_NO_DEFAULT_HEAP}@SysFreeMemSize{$else}nil{$endif};
    AllocMem: {$ifndef FPC_NO_DEFAULT_HEAP}@SysAllocMem{$else}nil{$endif};
    ReAllocMem: {$ifndef FPC_NO_DEFAULT_HEAP}@SysReAllocMem{$else}nil{$endif};
    MemSize: {$ifndef FPC_NO_DEFAULT_HEAP}@SysMemSize{$else}nil{$endif};
    InitThread: nil;
    DoneThread: nil;
    RelocateHeap: nil;
    GetHeapStatus: {$ifndef FPC_NO_DEFAULT_HEAP}@SysGetHeapStatus{$else}nil{$endif};
    GetFPCHeapStatus: {$ifndef FPC_NO_DEFAULT_HEAP}@SysGetFPCHeapStatus{$else}nil{$endif};
    TryGetMem: {$if not defined(FPC_NO_DEFAULT_HEAP) and not defined(HAS_MEMORYMANAGER)}@SysTryGetMem{$else}nil{$endif};
  ); {$ifdef FPC_NO_DEFAULT_HEAP} public name 'FPC_SYSTEM_MEMORYMANAGER'; {$endif}

{*****************************************************************************
                             Memory Manager
*****************************************************************************}

procedure GetMemoryManager(var MemMgr:TMemoryManager);
begin
  MemMgr := MemoryManager;
end;


procedure SetMemoryManager(const MemMgr:TMemoryManager);
begin
  MemoryManager := MemMgr;
{$if not defined(FPC_NO_DEFAULT_HEAP) and not defined(HAS_MEMORYMANAGER)}
  { a manager made from a copy of the default one, with its own GetMem, must
    not keep the default heap's TryGetMem }
  if (MemoryManager.TryGetMem=@SysTryGetMem) and (MemoryManager.GetMem<>@SysGetMem) then
    MemoryManager.TryGetMem := nil;
{$endif}
end;

function IsMemoryManagerSet:Boolean;
begin
{$if defined(HAS_MEMORYMANAGER) or defined(FPC_NO_DEFAULT_HEAP)}
  Result:=false;
{$else not FPC_NO_DEFAULT_HEAP}
  IsMemoryManagerSet := (MemoryManager.GetMem<>@SysGetMem)
    or (MemoryManager.FreeMem<>@SysFreeMem);
{$endif HAS_MEMORYMANAGER or FPC_NO_DEFAULT_HEAP}
end;

{$ifdef FPC_HAS_FEATURE_HEAP}
procedure GetMem(Out p:pointer;Size:ptruint);
begin
  p := MemoryManager.GetMem(Size);
end;

procedure GetMemory(Out p:pointer;Size:ptruint);
begin
  GetMem(p,size);
end;

procedure FreeMem(p:pointer;Size:ptruint);
begin
  MemoryManager.FreeMemSize(p,Size);
end;

procedure FreeMemory(p:pointer;Size:ptruint);
begin
  FreeMem(p,size);
end;


function GetHeapStatus:THeapStatus;
begin
  Result:=MemoryManager.GetHeapStatus();
end;


function GetFPCHeapStatus:TFPCHeapStatus;
begin
  Result:=MemoryManager.GetFPCHeapStatus();
end;


function MemSize(p:pointer):ptruint;
begin
  MemSize := MemoryManager.MemSize(p);
end;


function TryGetMem(size:ptruint):pointer;
begin
  if Assigned(MemoryManager.TryGetMem) then
    TryGetMem := MemoryManager.TryGetMem(Size)
  else
    TryGetMem := MemoryManager.GetMem(Size);
end;


{ Delphi style }
function FreeMem(p:pointer):ptruint;
begin
  FreeMem := MemoryManager.FreeMem(p);
end;

function FreeMemory(p:pointer):ptruint; cdecl;
begin
  FreeMemory := FreeMem(p);
end;

function GetMem(size:ptruint):pointer;
begin
  GetMem := MemoryManager.GetMem(Size);
end;

function GetMemory(size:ptruint):pointer; cdecl;
begin
  GetMemory := GetMem(size);
end;

function AllocMem(Size:ptruint):pointer;
begin
  AllocMem := MemoryManager.AllocMem(size);
end;


function ReAllocMem(var p:pointer;Size:ptruint):pointer;
begin
  ReAllocMem := MemoryManager.ReAllocMem(p,size);
end;

function ReAllocMemory(p:pointer;Size:ptruint):pointer; cdecl;
begin
  ReAllocMemory := ReAllocMem(p,size);
end;


{ Needed for calls from Assembler }
function fpc_getmem(size:ptruint):pointer;compilerproc;[public,alias:'FPC_GETMEM'];
begin
  fpc_GetMem := MemoryManager.GetMem(size);
end;

procedure fpc_freemem(p:pointer);compilerproc;[public,alias:'FPC_FREEMEM'];
begin
  MemoryManager.FreeMem(p);
end;

{$ifndef HAS_MEMORYMANAGER}
type

{
  We use 'fixed' size chunks for small allocations,
  os chunks with variable sized blocks for bigger allocations,
  and (almost) directly use os chunks for huge allocations.

  * a block is an area allocated by user
  * a chunk is a block plus our bookkeeping
  * an os chunk is a collection of chunks

  Memory layout:
    fixed:                  < CommonHeader >   [ ... user data ... ]
    variable:   [ VarHeader < CommonHeader > ] [ ... user data ... ]
    huge:         HugeChunk < CommonHeader >   [ ... user data ... ] (is HAS_SYSOSFREE)
    huge:   [ VarHugeHeader < CommonHeader > ] [ ... user data ... ] (is not HAS_SYSOSFREE)

  When all chunks in an os chunk are free, we keep one (freeOS1) around
  but otherwise it will be freed to the OS.
}

{$ifdef ENDIAN_LITTLE}
  {$define HEAP_INC_USE_SETS} { Potentially better codegen than “or 1 shl” etc. (at least on x86). Can be adapted for big endian, too, but I have no such platform to test. }
{$endif ENDIAN_LITTLE}

{ Manually optimize away barriers. }
{$if defined(CPUI386) or defined(CPUX86_64)}
  {$define HEAP_INC_ATOMICS_GENERATE_BARRIERS} { On x86 and x86-64, atomic operations automatically generate barriers. }
  { On x86 and x86-64, barriers are basically redundant...
    Search for “Neither Loads Nor Stores Are Reordered with Like Operations” in the Intel 64 and IA-32 Architectures Software Developer’s Manual. }
  {$define HEAP_INC_X86ISH_MEMORY_MODEL}
{$endif}

{$define HEAP_INC_CPU_GENERATES_DEPENDENCY_BARRIERS} { The only CPU in existence where ReadDependencyBarrier is not a no-op is DEC Alpha unsupported by FPC. }

  HeapInc = object
  const
    { Alignment requirement for blocks. All fixed sizes (among other things) are assumed to be divisible. }
    Alignment = 2 * sizeof(pointer);

  {$if sizeof(pointer) > 4}
    { 64-bit(ish) fixed chunk sizes:        ┌──── step = 16 ────┐┌─── step = 32 ────┐┌──── step = 48 ───┐┌ step 64 ┐ }
    FixedSizes: array[0 .. 15] of uint16 = (16, 32, 48, 64, 80, 96, 128, 160, 192, 224, 272, 320, 368, 416, 480, 544);
    MinFixedChunkSize = 16;               { #0  #1  #2  #3  #4  #5  #6   #7   #8   #9   #10  #11  #12  #13  #14  #15 }
    MaxFixedChunkSize = 544;
    SizeMinus1Div16ToIndex: array[0 .. (MaxFixedChunkSize - 1) div 16] of uint8 =
      {  16, 32, 48, 64, 80, 96, 112, 128, 144, 160, 176, 192, 208, 224, 240, 256, 272, 288, 304, 320, 336, 352, 368, 384, 400, 416, 432, 448, 464, 480, 496, 512, 528, 544 }
      (   0,  1,  2,  3,  4,  5,   6,   6,   7,   7,   8,   8,   9,   9,  10,  10,  10,  11,  11,  11,  12,  12,  12,  13,  13,  13,  14,  14,  14,  14,  15,  15,  15,  15);
  {$else sizeof(pointer) > 4}
    { 32-bit(ish) fixed chunk sizes:        ┌──── step = 8 ────┐┌ step 16 ─┐┌─ +24 ──┐┌── +32 ──┐ +40  +48  +56  +64 }
    FixedSizes: array[0 .. 16] of uint16 = (8, 16, 24, 32, 40, 48, 64, 80, 96, 120, 144, 176, 208, 248, 296, 352, 416);
    MinFixedChunkSize = 8;               { #0  #1  #2  #3  #4  #5  #6  #7  #8   #9  #10  #11  #12  #13  #14  #15  #16 }
    MaxFixedChunkSize = 416;
    SizeMinus1Div8ToIndex: array[0 .. (MaxFixedChunkSize - 1) div 8] of uint8 =
      {   8,  16,  24,  32,  40,  48,  56,  64,  72,  80,  88,  96, 104, 112, 120, 128, 136, 144, 152, 160, 168, 176, 184, 192, 200, 208 }
      (   0,   1,   2,   3,   4,   5,   6,   6,   7,   7,   8,   8,   9,   9,   9,  10,  10,  10,  11,  11,  11,  11,  12,  12,  12,  12,
      { 216, 224, 232, 240, 248, 256, 264, 272, 280, 288, 296, 304, 312, 320, 328, 336, 344, 352, 360, 368, 376, 384, 392, 400, 408, 416 }
         13,  13,  13,  13,  13,  14,  14,  14,  14,  14,  14,  15,  15,  15,  15,  15,  15,  15,  16,  16,  16,  16,  16,  16,  16,  16);
  {$endif sizeof(pointer) > 4}

    class function SizeMinus1ToIndex(sizeMinus1: SizeUint): SizeUint; static; inline; { sizeMinus1 + 1 ≤ MaxFixedChunkSize }
    class function IndexToSize(sizeIndex: SizeUint): SizeUint; static; inline;

  const
    SysOSAllocQuant = 64 * 1024;
    { Tuned so that first ChooseFixedArenaSize(High(FixedSizes)) fits 10 fixed chunks of the maximum size. }
    MinFixedArenaSize = {$if sizeof(pointer) > 4} 5 * 1024 + 15 * 32 {$else} 4 * 1024 + 5 * 32 {$endif};
    MaxFixedArenaSize = 64 * 1024;
    MaxKeptFixedArenas = 4;
    MaxOutgoingToFreeBytes = sizeof(pointer) * 1024; { Batch up to this much outgoing frees per thread. }

    { Bin index that corresponds to the minimum size ChooseFixedArenaSize can return.
      = VarSizeToBinIndex(MinFixedArenaSize - MinFixedArenaSize shr (FirstVarRangeP2 - FirstVarStepP2), roundUp := true) or so.
      Pure functions could be useful to calculate these with less hardcoding... }
    MinArenaBinIndex = {$if sizeof(pointer) > 4} 78 {$else} 69 {$endif};
    { Maximum size that can be added by AllocVar(isArenaMask := High(SizeUint)) to the original request.
      BinIndexToVarSize(MinArenaBinIndex) - 1 is possibly the (minimal) ideal value because it guarantees that
      there will be no tail left unusable for further arenas, but can be arbitrary. }
    MaxArenaOverallocation = {$if sizeof(pointer) > 4} 5536 {$else} 4256 {$endif} - 1;

  { Adjustable part ends here~ }

  const
    UsedFlag = 1 shl 0;
    PrevIsFreeFlag = 1 shl 1;
    FixedArenaFlag = 1 shl 2;
  {$ifndef HAS_SYSOSFREE}
    HugeLastFlag = 1 shl 2;
  {$endif}

    FixedChunkOffsetDivisor = 4; { Dividing arena offsets (= any fixed chunk sizes) by FixedChunkOffsetDivisor must give even values.
                                   This evenness is required only for ENDIAN_BIG, but for simplicity is always maintained. }

    VarSizeQuant = 1 shl 5; {$if VarSizeQuant <> 32} {$error Should in principle work but explanations below assume exactly 32. :)} {$endif}
    VarSizeMask = uint32(-VarSizeQuant);
    TrailingSentinelChunkSize = 0; { VarOSChunks end in a permanently used block of size 0 (TrailingSentinelChunkSize). This replaces explicit LastFlag. }

    { Variable chunk sizes, not counting extra MaxFixedChunkSize added to each of these:

      32 sizes in the range +1 ..   1 024 (2^10) rounded up to the multiple of     32 = 2^ 5, + 0,                max =     1 024 =            %100 0000 0000
      32 sizes in the range +1 ..   2 048 (2^11) rounded up to the multiple of     64 = 2^ 6, + 1024,             max =     3 072 =           %1100 0000 0000
      32 sizes in the range +1 ..   4 096 (2^12) rounded up to the multiple of    128 = 2^ 7, + 1024 + 2048,      max =     7 168 =         %1 1100 0000 0000
      32 sizes in the range +1 ..   8 192 (2^13) rounded up to the multiple of    256 = 2^ 8, + 2^10 + .. + 2^12, max =    15 360 =        %11 1100 0000 0000
      32 sizes in the range +1 ..  16 384 (2^14) rounded up to the multiple of    512 = 2^ 9, + 2^10 + .. + 2^13, max =    31 744 =       %111 1100 0000 0000
      32 sizes in the range +1 ..  32 768 (2^15) rounded up to the multiple of  1 024 = 2^10, + 2^10 + .. + 2^14, max =    64 512 =      %1111 1100 0000 0000
      32 sizes in the range +1 ..  65 536 (2^16) rounded up to the multiple of  2 048 = 2^11, + 2^10 + .. + 2^15, max =   130 048 =    %1 1111 1100 0000 0000
      32 sizes in the range +1 .. 131 072 (2^17) rounded up to the multiple of  4 096 = 2^12, + 2^10 + .. + 2^16, max =   261 120 =   %11 1111 1100 0000 0000
      32 sizes in the range +1 .. 262 144 (2^18) rounded up to the multiple of  8 192 = 2^13, + 2^10 + .. + 2^17, max =   523 264 =  %111 1111 1100 0000 0000
      32 sizes in the range +1 .. 524 288 (2^19) rounded up to the multiple of 16 384 = 2^14, + 2^10 + .. + 2^18, max = 1 047 552 = %1111 1111 1100 0000 0000 }

    FirstVarRangeP2 = 10;
    FirstVarStepP2 = 5; {$if 1 shl FirstVarStepP2 <> VarSizeQuant} {$error :|} {$endif}
    VarSizeClassesCount = 10;
    VarSizesPerClass = 32;
    VarSizesCount = VarSizeClassesCount * VarSizesPerClass;
    L0BinSize = 32;

    { Minimum size of the chunk that can be added to varFree.
      Medium chunks can be smaller than this, all the way down to MinAnyVarChunkSize defined later in terms of things it must fit;
      they aren’t visible for varFree searches but are visible for merging with freed neighbors. }
    MinSearchableVarChunkSize = (MaxFixedChunkSize + 1 shl FirstVarStepP2 + VarSizeQuant - 1) and -VarSizeQuant;
    MaxVarChunkSize = (MaxFixedChunkSize + (1 shl VarSizeClassesCount - 1) shl FirstVarRangeP2) and -VarSizeQuant; {$if MaxVarChunkSize <> MaxFixedChunkSize + 1047552} {$error does not match the explanation above :D} {$endif}

    class function VarSizeToBinIndex(size: uint32; roundUp: boolean): uint32; static; inline; { roundUp is constant. }
    class function BinIndexToVarSize(binIndex: uint32): uint32; static; inline;
    class function IsFixedHeader(h: uint16): boolean; static; inline;

  type
    { Common header of any memory chunk, residing immediately to the left of the ~payload~ (block).

      Fixed chunk header:
      h[0:15] = negative offset from the user part of this chunk to the user part of the first chunk in the arena, divided by FixedChunkOffsetDivisor, minus 2.
      arena = <user pointer> + SizeInt(int16(h[0:15])) * FixedChunkOffsetDivisor - (FixedArenaDataOffset + CommonHeaderSize - 2 * FixedChunkOffsetDivisor).

      This is an optimization for x86: with the SizeInt(int16(h[0:15])) value ready, formula above folds into 1 LEA instruction.
      This also means that the maximum supported arena size is High(int16) * FixedChunkOffsetDivisor − ε = 128 KB − ε, so careful.
      (Here, ε is various small adjustments: that “minus 2”, and overallocations made along the way.)

      The overlap with the last two bytes of VarHeader.sizeFlags is used to distinguish between fixed and variable/huge chunks.

      Little-endian:
      sizeFlags[0:7] sizeFlags[8:15] sizeFlags[16:23] sizeFlags[24:31]
                                             h[ 0: 7]         h[ 8:15]
      In this case, assuming sizeFlags is never larger than 2 GB, sizeFlags[31] is 0 and overlaps with h[15].
      h[0:15] is a negative offset, so h[15] is usually 1 as a sign bit, except for the first chunk in the arena whose offset is 0.
      That’s why we subtract extra 2, guaranteeing h[15] = 1 for fixed chunks.

      Big-endian:
      sizeFlags[31:24] sizeFlags[23:16] sizeFlags[15:8] sizeFlags[7:0]
                                                h[15:8]         h[7:0]
      sizeFlags is always odd thanks to UsedFlag; h is always even thanks to the FixedChunkOffsetDivisor choice and to subtracting 2 instead of, say, 1.
      So h[0] = 0 for fixed chunks.

      Variable chunks are further distinguished from huge chunks with “sizeFlags >= VarSizeQuant” (which is equivalent to “sizeFlags and VarSizeMask <> 0”),
      relying on the fact that variable chunks can’t have zero size.
      When not HAS_SYSOSFREE, this happens naturally: sizeFlags overlap with VarHugeHeader.flags.
      When HAS_SYSOSFREE, AllocHuge fakes the sizeFlags value that would fail the initial test for a fixed chunk and then also fail “sizeFlags >= VarSizeQuant”;
        sizeFlags = 1 works for both endiannesses. }

    pCommonHeader = ^CommonHeader;
    CommonHeader = record
      h: uint16;
    end;

    pThreadState = ^ThreadState;

    { Chunk that has been freed. Reuses the now-uninteresting payload, so payload must always fit its size.
      Used for fixed freelists and cross-thread to-free queue. }
    pFreeChunk = ^FreeChunk;
    FreeChunk = record
      next: pFreeChunk;
    end;

    { If HAS_SYSOSFREE, allocated via SysOSAlloc.
      If not HAS_SYSOSFREE, allocated via gs.huge.Alloc and has VarHugeHeader to the left (so not really an OS chunk...). }
    pOSChunkBase = ^OSChunkBase;
    OSChunkBase = object { Shared between VarOSChunk and HugeChunk. }
    {$ifdef HAS_SYSOSFREE}
      size: SizeUint; { Full size asked from SysOSAlloc. If not HAS_SYSOSFREE, use pVarHugeHeader(@this chunk)[-1].size - VarHugeManager.HeaderSize instead. :D }
    {$endif HAS_SYSOSFREE}
    end;

    pFixedArena = ^FixedArena;
    FixedArena = record
      { Allocated with AllocVar(isArenaMask := High(SizeUint)), so has VarHeader to the left.

        Data starts at FixedArenaDataOffset and spans for “maxSize” (virtual value, does not exist directly) bytes, of which:
        — first “formattedSize” are either allocated (“used”; counted in usedSizeMinus1) or in the freelist (firstFreeChunk; size = “formattedSize” - (usedSizeMinus1 + 1)),
        — the rest “maxSize” - “formattedSize” are yet unallocated space.

        This design, together with tracking free chunks per FixedArena rather than per fixed size, trivializes reusing the fixed arenas.
        Chopping all available space at once would get rid of the “unallocated space” entity, but is a lot of potentially wasted work:
        https://gitlab.com/freepascal.org/fpc/source/-/issues/40447.

        Values are multiples of the chunk size instead of counts (could be chunksUsed, chunksFormatted, chunksMax) to save on multiplications.
        Moreover, instead of “maxSize” from the explanation above, almostFullThreshold is used, which is such a value that the chunk is full if usedSizeMinus1 - chunk size >= almostFullThreshold.
        maxSize = RoundUp(almostFullThreshold + chunk size + 1, chunk size).
        Reasons are, calculating almostFullThreshold does not require division, and it is more convenient (in terms of code generation) for AllocFixed / FreeFixed.

        “formattedSize” is a virtual value, too; it equals to usedSizeMinus1 + 1 + <total size of the freelist> and is used only when said freelist is empty, so is in practice int32(usedSizeMinus1) + 1 (see AllocFixed). }

      firstFreeChunk: pFreeChunk;
      prev, next: pFixedArena;
      usedSizeMinus1, almostFullThreshold: uint32;
      sizeIndex, chunkSize: uint16;
      sizeWithoutTrailingPadding: record end;
    end;

    pVarOSChunk = ^VarOSChunk;
    VarOSChunk = object(OSChunkBase)
      prev, next: pVarOSChunk;
    {$ifdef FPC_HAS_FEATURE_THREADING}
      threadState: pThreadState; { Protected with gs.lock. Nil if orphaned. }
    {$endif}
    end;

    pVarHeader = ^VarHeader;
    VarHeader = record
      { Negative offset from the end of this VarHeader to owning VarOSChunk, friendlier to x86 LEA instruction than the more obvious positive variant.
        Truly required only under FPC_HAS_FEATURE_THREADING and could be removed otherwise, but this does not matter enough to bother, I guess.
        Moreover, accessing VarOSChunk could have been useful beyond multithreading, it just so happens it isn’t. }
      ofsToOs: int32;

      { sizeFlags[0:2] = UsedFlag, PrevIsFreeFlag, FixedArenaFlag.
        sizeFlags and VarSizeMask = chunk size.
        Also last 2 bytes are interpreted as CommonHeader to distinguish from a fixed chunk; see the comment on CommonHeader. }
      sizeFlags: uint32;
    end; {$if sizeof(VarHeader) <> 8} {$error unexpected VarHeader size...} {$endif}

    { Reuses the payload of variable chunks whose sizeFlags and UsedFlag = 0, so variable chunk payload must always fit its size. }
    pFreeVarChunk = ^FreeVarChunk;
    FreeVarChunk = record
      prev, next: pFreeVarChunk;
      binIndex: uint32;
      sizeWithoutTrailingPadding: record end;
    end;

    { Placed at the end of the free variable chunks that have occupied chunks to the right, thus immediately to the left of such an occupied chunk. }
    pFreeVarTail = ^FreeVarTail;
    FreeVarTail = record
      size: uint32;
    end;

  {$ifdef HEAP_INC_USE_SETS}
    Set32 = set of 0 .. 31;
  {$endif HEAP_INC_USE_SETS}

    VarFreeMap = object
      { Two-level bitfield that allows to search for minimal-size fits (up to the quantization) using up to two “Bsf”s.
        Bit 1 in L1 means that the corresponding cell of L0 is non-0.
        Bit 1 in L0 means that the corresponding cell of bins is non-nil. }
      L1: uint32;
      L0: array[0 .. (VarSizesCount + L0BinSize - 1) div L0BinSize - 1] of uint32;
      bins: array[0 .. VarSizesCount - 1] of pFreeVarChunk;
      { As an optimization, Add.binIndex can also be a size (will be rounded down), assuming VarSizesCount <= MinSearchableVarChunkSize. }
    {$if VarSizesCount > MinSearchableVarChunkSize} {$error assumption above does not hold} {$endif}
      procedure Add(c: pFreeVarChunk; binIndex: SizeUint);
      procedure Remove(c: pFreeVarChunk);
      function Find(binIndex: SizeUint): pFreeVarChunk;
      function FindSmaller(binIndex: SizeUint): pFreeVarChunk;
    {$ifdef FPC_HAS_FEATURE_THREADING}
      procedure Consume(var prey: VarFreeMap);
    {$endif FPC_HAS_FEATURE_THREADING}
    end;

    ThreadState = object
      emptyArenas: pFixedArena; { Empty fixed arenas to be reused instead of slower AllocVar. Singly linked list, “prev”s are garbage. }
      nEmptyArenas: SizeUint; { # of items in emptyArenas. }
      freeOS1: pVarOSChunk; { Just one cached empty OS chunk so that borderline (free + alloc) × N scenarios don’t lead to N OS allocations. }
      used, maxUsed {$ifdef HAS_SYSOSFREE}, allocated, maxAllocated {$endif}: SizeUint; { “maxUsed” and “maxAllocated” include gs.hugeUsed; “used” and “allocated” don’t. }

      { Fixed arenas with at least 1 free chunk (including unformatted space), but not completely empty.
        Fixed arenas that become completely empty are moved to emptyArenas, completely full are... not present in any list. }
      partialArenas: array[0 .. High(FixedSizes)] of pFixedArena;

      varOS: pVarOSChunk;
      varFree: VarFreeMap;

    {$ifdef FPC_HAS_FEATURE_THREADING}
      incomingToFree: pFreeChunk; { Free requests from other threads, atomic. }
      { Note it’s better to physically place incomingToFree on a separate or cold cache line to avoid false sharing.
        Presently, it physically resides between the last bins of varFree and allocatedByFullArenas, both of which are not the hottest places.
        Ideally 64-byte padding can be added before and after incomingToFree (assuming 64-byte cache lines), but this means using extra 128 bytes.
        Or even more ideally, “incomingToFree: record ... end align 64” could be used, but threadvar alignment is presently broken anyway. }
    {$endif FPC_HAS_FEATURE_THREADING}

      { Only to calculate preferable new fixed arena sizes...
        (Updated infrequently, as opposed to possible “usedPerArena”. When a new arena is required, all existing arenas of its size are full.) }
      allocatedByFullArenas: array[0 .. High(FixedSizes)] of uint32; { SizeUint is not obligatory, overflow is tolerable. }

    {$ifdef FPC_HAS_FEATURE_THREADING}
      { Outgoing to-free requests from this thread, batched to reduce lock & atomic usage at the cost of keeping up to MaxOutgoingToFreeBytes per thread. }
      outgoingToFree: pFreeChunk;
      outgoingToFreeBytes: SizeUint;
    {$endif FPC_HAS_FEATURE_THREADING}

    {$if defined(SUPPORT_INIT_HEAP_PROCESS_WIDE) and defined(HAS_SYSOSFREE)}
      prev, next: pThreadState; { For gs.threads. }
    {$endif SUPPORT_INIT_HEAP_PROCESS_WIDE and HAS_SYSOSFREE}

      poisoned: boolean; { Catch allocations after FinalizeHeap (sometimes). }
      failQuietly: boolean; { Set by SysTryGetMem: AllocFailed returns nil instead of HandleError(203). }

    {$ifdef DEBUG_HEAP_INC}
      procedure Dump(var f: text);
    {$endif}

      function ChooseFixedArenaSize(sizeIndex: SizeUint): SizeUint; inline;
      function AllocFixed(sizeIndex: SizeUint): pointer; {$ifndef DEBUG_HEAP_INC} inline; {$endif}
      { h is always int16(pCommonHeader(p)[-1]), but the caller should already have it to decide to use FreeFixed, so avoid re-reading. }
      function FreeFixed(p: pointer; h: SizeInt {$ifdef FPC_HAS_FEATURE_THREADING}; mayBeCrossThread: boolean {$endif}): SizeUint; {$ifndef DEBUG_HEAP_INC} inline; {$endif}
      procedure FreeEmptyArenas;
      procedure ReplaceFreeOS1(&with: pVarOSChunk); inline;
      procedure Poison; inline;
      function AllocateOSChunk(minSize: SizeUint): pVarOSChunk;

      function AllocVar(size: SizeUint; isArenaMask: SizeUint): pointer;
      function FreeVar(p: pointer): SizeUint;
      function TryResizeVar(p: pointer; size: SizeUint): pointer;

    {$ifdef HAS_SYSOSFREE}
      class function AddToHugeUsed(delta: SizeInt): SizeUint; static;
    {$endif HAS_SYSOSFREE}
      function AllocHuge(size: SizeUint): pointer; {$ifndef HAS_SYSOSFREE} inline; {$endif}
      function FreeHuge(p: pointer): SizeUint; {$ifndef HAS_SYSOSFREE} inline; {$endif}
      function TryResizeHuge(p: pointer; size: SizeUint): pointer; {$ifndef HAS_SYSOSFREE} inline; {$endif}
      procedure UpdateMaxStats(hugeUsed: SizeUint);

    {$ifdef FPC_HAS_FEATURE_THREADING}
      procedure FreeToFreeList(tf: pFreeChunk); inline;
      procedure FlushIncomingToFree;

    type
      OutgoingToFreeBatch = record
        threadsHashtable: record { Fixed at 32 bytes to manually zero by writing four uint64s. }
        case integer of
          0: (h1: array[0 .. 31] of uint8); { 0 = empty, >0 = points to the (value - 1)-th cell of (threadStates, first, last). }
          1: (zero: array[0 .. 3] of uint64);
        end;
        orphanedVOs: pVarOSChunk;
        nThreads: SizeUint;
        threadStates: array[0 .. length(OutgoingToFreeBatch.threadsHashtable.h1) div 2 - 1] of pThreadState; { 50% load factor, up to 16 threads per batch. }
        first: array[0 .. High(OutgoingToFreeBatch.threadStates)] of pFreeChunk;
        last: array[0 .. High(OutgoingToFreeBatch.threadStates)] of pFreeChunk;
      end;

      function PushOutgoingToFree(p: pointer; size: SizeUint): SizeUint;
      procedure FlushOutgoingToFree;
      procedure CollectOutgoingToFreeBatch(out b: OutgoingToFreeBatch);

      procedure Orphan;
      procedure AdoptArena(arena: pFixedArena); inline;
      procedure AdoptVarOwner(p: pointer); { Adopts the OS chunk that contains p. Must be performed under gs.lock. }

    {$ifndef FPC_SECTION_THREADVARS}
      procedure FixupSelfPtr;
    {$endif ndef FPC_SECTION_THREADVARS}
    {$endif FPC_HAS_FEATURE_THREADING}
    end;

  {$ifdef HAS_SYSOSFREE}
    pHugeChunk = ^HugeChunk;
    HugeChunk = object(OSChunkBase)
    end;
  {$else HAS_SYSOSFREE}
    { Is SysOSFree is unavailable, manage huge chunks like variable chunks but with own specifics. }
    pVarHugeHeader = ^VarHugeHeader;
    VarHugeHeader = record
      size: SizeUint;
    {$if sizeof(SizeUint) > sizeof(uint32)} pad: array[0 .. sizeof(SizeUint) - sizeof(uint32) - 1] of byte; {$endif}
      flags: uint32; { Interpreted as VarHeader.sizeFlags when distinguishing from a variable chunk. }
    end; {$if sizeof(VarHugeHeader) mod Alignment <> 0} {$error VarHugeHeader is assumed to be a multiple of Alignment.} {$endif}

    pFreeVarHugeChunk = pFreeVarChunk; { Reuse definitions (binIndex is unused). }
    FreeVarHugeChunk = FreeVarChunk;

    pFreeVarHugeTail = ^FreeVarHugeTail;
    FreeVarHugeTail = record
      size: SizeUint;
    end;

    VarHugeManager = object
    const
      Quant = 32 * 1024;
      MinSearchable = 64 * 1024;
      HeaderSize = sizeof(VarHugeHeader);
      FreeVarHugeTailSize = sizeof(FreeVarHugeTail);
    var
      freelist: pFreeVarHugeChunk;
      lastChunk: pointer;
      lastAllocWasSbrkish: boolean;
      used, allocated: SizeUint;
    {$ifdef FPC_HAS_FEATURE_THREADING}
      lock: TRTLCriticalSection;
    {$endif FPC_HAS_FEATURE_THREADING}
    {$ifdef DEBUG_HEAP_INC}
      nRanges: SizeUint;
      ranges: array[0 .. 39] of pointer;
    {$endif DEBUG_HEAP_INC}
      function Alloc(size, minSize: SizeUint; countInUsed: boolean): pointer;
      function Free(p: pointer; countInUsed: boolean): SizeUint;
      function TryResize(p: pointer; size: SizeUint): pointer;
      function TryResizeAndUnlock(p: pointer; size: SizeUint): pointer; { Performed under the lock, always releases it; separate from TryResize only to easily recursively call itself. }
      { AllocMore/New are performed under the lock and release it on failure (because the failure usually throws). }
      function AllocMore(size: SizeUint; sbrkProcd: pBoolean = nil): pFreeVarHugeChunk;
      function AllocNew(size: SizeUint): pFreeVarHugeChunk;
      procedure AddToFreelist(fv: pointer);
      procedure RemoveFromFreelist(fv: pointer);
    end;
  {$endif HAS_SYSOSFREE}

    GlobalState = object
    const
      LockInitializedProcessWide = -1; { Special lockUse value to support DLL_PROCESS_ATTACH / DLL_PROCESS_DETACH-like mechanism. }
    var
    {$ifdef HAS_SYSOSFREE}
      hugeUsed: SizeUint; { Same as non-existing “hugeAllocated” as huge chunks don’t have free space.
                            Atomic, but can be read unprotected if unreliability is tolerable.
                            Huge chunks don’t have thread affinity, so are tracked here. Presently, this value is added to all memory statistics.
                            Not a good idea and makes multithreaded statistics a strange and unreliable mix, but alternatives are even worse. }
    {$endif HAS_SYSOSFREE}

    {$ifdef FPC_HAS_FEATURE_THREADING}
      lock: TRTLCriticalSection;
      lockUse: int32;
      orphanedThreadCounter: uint32; { Protected by gs.lock, but FlushOutgoingToFree reads it unprotected with a ReadBarrier afterwards to order this with Orphan’s zeroing of threadStates. }
    {$ifdef SUPPORT_INIT_HEAP_PROCESS_WIDE}
      askedForProcessWideLockInitialization: boolean;
    {$endif SUPPORT_INIT_HEAP_PROCESS_WIDE}

      { Like ThreadState.varFree but over orphaned OS chunks. Protected by gs.lock. }
      varFree: VarFreeMap;
    {$if defined(SUPPORT_INIT_HEAP_PROCESS_WIDE) and defined(HAS_SYSOSFREE)}
      threads: pThreadState;
    {$endif SUPPORT_INIT_HEAP_PROCESS_WIDE and HAS_SYSOSFREE}
    {$endif FPC_HAS_FEATURE_THREADING}

    {$ifndef HAS_SYSOSFREE}
      huge: VarHugeManager;
    {$endif not HAS_SYSOSFREE}
    end;

    class function AllocFailed: pointer; static;

  class var
    gs: GlobalState;
{$ifdef FPC_HAS_FEATURE_THREADING}
  class threadvar
{$endif FPC_HAS_FEATURE_THREADING}
    thisTs: ThreadState;

  const
    CommonHeaderSize = sizeof(CommonHeader);
  {$if MinFixedChunkSize < CommonHeaderSize + sizeof(FreeChunk)} {$error MinFixedChunkSize does not fit CommonHeader + FreeChunk.} {$endif}
    FixedArenaDataOffset = (PtrUint(@FixedArena(nil^).sizeWithoutTrailingPadding) + CommonHeaderSize + Alignment - 1) and -Alignment - CommonHeaderSize;
    VarHeaderSize = sizeof(VarHeader);
    FreeVarTailSize = sizeof(FreeVarTail);
    VarOSChunkDataOffset = (sizeof(VarOSChunk) + VarHeaderSize + Alignment - 1) and -Alignment - VarHeaderSize;
  {$ifdef HAS_SYSOSFREE}
    HugeChunkDataOffset = (sizeof(HugeChunk) + sizeof(VarHeader.sizeFlags) + Alignment - 1) and -Alignment; { Includes trailing sizeFlags. }
  {$endif HAS_SYSOSFREE}
    MinAnyVarChunkSize = (sizeof(VarHeader) + PtrUint(@FreeVarChunk(nil^).sizeWithoutTrailingPadding) + sizeof(FreeVarTail) + VarSizeQuant - 1) and -VarSizeQuant;
  end;

  class function HeapInc.SizeMinus1ToIndex(sizeMinus1: SizeUint): SizeUint;
  begin
    result := {$if sizeof(pointer) > 4} SizeMinus1Div16ToIndex[sizeMinus1 div 16] {$else} SizeMinus1Div8ToIndex[sizeMinus1 div 8] {$endif};
  end;

  class function HeapInc.IndexToSize(sizeIndex: SizeUint): SizeUint;
  begin
    result := FixedSizes[sizeIndex];
  end;

  class function HeapInc.VarSizeToBinIndex(size: uint32; roundUp: boolean): uint32;
  var
    binClassIndex: uint32;
  begin
    { Honestly can’t explain the code, it’s made from and equivalent to https://gitlab.com/freepascal.org/fpc/source/-/blob/6ed0a74f54327e07f33e66ddcc4fb5eb8d808dd8/rtl/inc/heap.inc#L503.
      Basic idea is that size class breakpoints of the form %11..1100_0000_0000 are converted to %11..11 for simple BSR by adding %11_1111_1111 = 1 shl FirstVarRangeP2 - 1,
      but the rest, in particular applying roundUp, is magic that is somehow equivalent to the original but uses 1/3 of its instructions. }
    inc(size, 1 shl FirstVarRangeP2 - MaxFixedChunkSize - ord(roundUp));
    binClassIndex := BsrDWord(size or 1); { Off by +FirstVarRangeP2. “or 1” is not required logically, just triggers node_not_zero optimization. }
    result := uint32(uint32(binClassIndex * VarSizesPerClass) + size shr uint32(binClassIndex - (FirstVarRangeP2 - FirstVarStepP2))) - (FirstVarRangeP2 * VarSizesPerClass + 1 shl (FirstVarRangeP2 - FirstVarStepP2) + ord(not roundUp));
  end;

  class function HeapInc.BinIndexToVarSize(binIndex: uint32): uint32;
  begin
    { Same. }
    result := uint32((1 shl (FirstVarRangeP2 - FirstVarStepP2) + 1 + binIndex mod VarSizesPerClass) shl uint32(binIndex div VarSizesPerClass + FirstVarStepP2)) - (1 shl FirstVarRangeP2 - MaxFixedChunkSize);
  end;

  class function HeapInc.IsFixedHeader(h: uint16): boolean;
  begin
    { See the comment on CommonHeader. }
  {$if defined(ENDIAN_LITTLE)}
    result := int16(h) < 0; { Logically “h and (1 shl 15) <> 0”, but int16(h) < 0 saves 2 code bytes on x86 when h comes from a register. }
  {$elseif defined(ENDIAN_BIG)}
    result := h and 1 = 0;
  {$else} {$error endian?}
  {$endif};
  end;

  procedure HeapInc.VarFreeMap.Add(c: pFreeVarChunk; binIndex: SizeUint);
  var
    next: pFreeVarChunk;
    iL0: SizeUint;
    vL0 {$ifdef HEAP_INC_USE_SETS}, vL1 {$endif}: uint32;
  begin
    if binIndex >= VarSizesCount then
      if binIndex >= MaxVarChunkSize then { Large sizes go to the last bin, assuming searches never search for more than MaxVarChunkSize. }
        binIndex := VarSizesCount - 1
      else
        binIndex := VarSizeToBinIndex(binIndex, false);

    next := bins[binIndex];
    c^.prev := nil;
    c^.next := next;
    c^.binIndex := binIndex;
    bins[binIndex] := c;
    if Assigned(next) then
      next^.prev := c
    else
    begin
      iL0 := binIndex div L0BinSize;
      vL0 := L0[iL0];
    {$ifdef HEAP_INC_USE_SETS}
      vL1 := L1;
      Include(Set32(vL1), iL0);
      L1 := vL1;
      Include(Set32(vL0), binIndex mod L0BinSize);
      L0[iL0] := vL0;
    {$else}
      L1 := L1 or uint32(1) shl iL0;
      L0[iL0] := vL0 or uint32(1) shl (binIndex mod L0BinSize);
    {$endif}
    end;
  end;

  procedure HeapInc.VarFreeMap.Remove(c: pFreeVarChunk);
  var
    prev, next: pFreeVarChunk;
    binIndex, iL0: SizeUint;
    v: uint32;
  begin
    prev := c^.prev;
    next := c^.next;
    if Assigned(next) then
      next^.prev := prev;
    if Assigned(prev) then
      prev^.next := next
    else
    begin
      binIndex := c^.binIndex;
      bins[binIndex] := next;
      if not Assigned(next) then
      begin
        iL0 := binIndex div L0BinSize;
      {$ifdef HEAP_INC_USE_SETS}
        v := L0[iL0];
        Exclude(Set32(v), binIndex mod L0BinSize);
        L0[iL0] := v;
        if v = 0 then
        begin
          v := L1;
          Exclude(Set32(v), iL0);
          L1 := v;
        end;
      {$else}
        v := L0[iL0] xor (uint32(1) shl (binIndex mod L0BinSize));
        L0[iL0] := v;
        if v = 0 then
          L1 := L1 xor (uint32(1) shl iL0);
      {$endif}
      end;
    end;
  end;

  function HeapInc.VarFreeMap.Find(binIndex: SizeUint): pFreeVarChunk;
  var
    mask: uint32;
  begin
    result := bins[binIndex];
    if Assigned(result) then
      exit;
    mask := L0[binIndex div L0BinSize] shr (binIndex mod L0BinSize); { Logically should be “1 + binIndex mod L0BinSize” but the bit that represents the binIndex-th bin is 0 anyway. }
    if mask <> 0 then
      exit(bins[binIndex + BsfDWord(mask or 1 shl (L0BinSize - 1))]); { In these two BsfDWords, ensuring the highest bit to be set is just an optimization, as long as the supposed alternative from https://gitlab.com/freepascal.org/fpc/source/-/issues/41179 does not work. }
    mask := L1 and (SizeUint(-2) shl (binIndex div L0BinSize));
    if mask <> 0 then
    begin
      binIndex := BsfDWord(mask or 1 shl (L0BinSize - 1)); { Index at L0. }
      result := bins[binIndex * L0BinSize + BsfDWord(L0[binIndex] or 1 shl (L0BinSize - 1))]; { Careful, this time “or 1 shl (L0BinSize - 1)” is NOT an optimization: unsynchronized gs.varFree.Find can read zero from L0[binIndex]. }
    end;
  end;

  function HeapInc.VarFreeMap.FindSmaller(binIndex: SizeUint): pFreeVarChunk;
  var
    mask: uint32;
  begin
    mask := L0[binIndex div L0BinSize] and (uint32(1) shl (binIndex mod L0BinSize) - 1);
    if mask <> 0 then
      exit(bins[binIndex and SizeUint(-L0BinSize) + BsrDWord(mask or 1)]);
    result := nil;
    mask := L1 and (uint32(1) shl (binIndex div L0BinSize) - 1);
    if mask <> 0 then
    begin
      binIndex := BsrDWord(mask or 1);
      result := bins[binIndex * L0BinSize + BsrDWord(L0[binIndex] or 1)];
    end;
  end;

{$ifdef FPC_HAS_FEATURE_THREADING}
  procedure HeapInc.VarFreeMap.Consume(var prey: VarFreeMap);
  var
    fvFirst, fvLast, fvNext: pFreeVarChunk;
    l1Left, l0Left: uint32;
    l0Index, binIndex: SizeUint;
  begin
    l1Left := prey.L1;
    self.L1 := self.L1 or l1Left;
    prey.L1 := 0;
    while l1Left <> 0 do
    begin
      l0Index := BsfDWord(l1Left or 1 shl (L0BinSize - 1));
      l0Left := prey.L0[l0Index];
      self.L0[l0Index] := self.L0[l0Index] or l0Left;
      prey.L0[l0Index] := 0;
      repeat
        binIndex := l0Index * L0BinSize + BsfDWord(l0Left or 1 shl (L0BinSize - 1));
        { Prepend prey.bins[binIndex] to self.bins[binIndex]. }
        fvFirst := prey.bins[binIndex];
        prey.bins[binIndex] := nil;
        fvLast := fvFirst;
        while Assigned(fvLast^.next) do
          fvLast := fvLast^.next;
        fvNext := self.bins[binIndex];
        fvLast^.next := fvNext;
        if Assigned(fvNext) then
          fvNext^.prev := fvLast;
        self.bins[binIndex] := fvFirst;
        l0Left := l0Left and (l0Left - 1);
      until l0Left = 0;
      l1Left := l1Left and (l1Left - 1); { Exclude the least significant set bit; same as dec(l1Left, uint32(1) shl l0Index). }
    end;
  end;
{$endif FPC_HAS_FEATURE_THREADING}

{$ifdef DEBUG_HEAP_INC}
  procedure HeapInc.ThreadState.Dump(var f: text);
  var
    i: SizeInt;
    fix: pFixedArena;
  {$ifndef HAS_SYSOSFREE}
    hf: pFreeVarHugeChunk;
    iHugeRange: SizeInt;
  {$endif not HAS_SYSOSFREE}
    vOs: pVarOSChunk;
    p: pointer;
    needLE, anything: boolean;

    procedure MaybeLE;
    begin
      if needLE then
        writeln(f);
      needLE := false;
    end;

    procedure DumpVarFree(const varFree: VarFreeMap; const name: shortstring);
    var
      i: SizeInt;
      vf: pFreeVarChunk;
    begin
      if varFree.L1 = 0 then
        exit;
      MaybeLE;
      write(f, name, LineEnding, 'L1:');
      for i := 0 to VarSizesCount div L0BinSize - 1 do
        if varFree.L1 shr i and 1 <> 0 then
        begin
          write(f, ' #', i, ' ', BinIndexToVarSize(i * L0BinSize), '-');
          if i = VarSizesCount div L0BinSize - 1 then
            write(f, 'inf')
          else
            write(f, BinIndexToVarSize((i + 1) * L0BinSize) - 1);
        end;
      writeln(f);
      write(f, 'L0 (bins):');
      for i := 0 to VarSizesCount - 1 do
      begin
        if varFree.L0[SizeUint(i) div L0BinSize] shr (SizeUint(i) mod L0BinSize) and 1 <> 0 then
        begin
          write(f, ' #', i, ' ', BinIndexToVarSize(i), '-');
          if i = VarSizesCount - 1 then
            write(f, 'inf')
          else
            write(f, BinIndexToVarSize(i + 1) - 1);
        end;
        if Assigned(varFree.bins[i]) then
        begin
          write(f, ' (');
          vf := varFree.bins[i];
          repeat
            if Assigned(vf^.prev) then write(f, ' ');
            write(f, HexStr(PtrUint(vf), 1 + BsrQWord(PtrUint(vf)) div 4), ':', pVarHeader(vf)[-1].sizeFlags and VarSizeMask);
            vf := vf^.next;
          until not Assigned(vf);
          write(f, ')');
        end;
      end;
      writeln(f);
      needLE := true;
    end;

  {$ifdef FPC_HAS_FEATURE_THREADING}
    procedure DumpToFree(tf: pFreeChunk; const name: shortstring);
    begin
      if not Assigned(tf) then
        exit;
      MaybeLE;
      write(f, name, ':');
      repeat
        write(f, ' ', pAnsiChar('vf')[ord(IsFixedHeader(pCommonHeader(pointer(tf) - CommonHeaderSize)^.h))], ' ', SysMemSize(tf));
        tf := tf^.next;
      until not Assigned(tf);
      writeln(f);
      needLE := true;
    end;
  {$endif FPC_HAS_FEATURE_THREADING}

  {$ifndef HAS_SYSOSFREE}
    procedure DumpHugeSizeFlags(h: pVarHugeHeader);
    begin
      write(f, 'size ', h^.size);
      if h^.flags and UsedFlag <> 0 then
        write(f, ', used')
      else
      begin
        write(f, ', f r e e');
        if h^.flags and HugeLastFlag = 0 then
            write(f, ' (tail ', pFreeVarHugeTail(pointer(h) + h^.size - VarHugeManager.FreeVarHugeTailSize)^.size, ')');
      end;
      if h^.flags and PrevIsFreeFlag <> 0 then
        write(f, ', prev. is free');
      if h^.flags and HugeLastFlag <> 0 then
        write(f, ', last');
    end;
  {$endif HAS_SYSOSFREE}

  begin
    writeln(f, 'used = ', used,
    {$ifdef HAS_SYSOSFREE} ', allocated = ', allocated, ', hugeUsed = ', gs.hugeUsed, {$else} ', huge.allocated = ', gs.huge.allocated, ', huge.used = ', gs.huge.used, {$endif}
      ', maxUsed = ', maxUsed {$ifdef HAS_SYSOSFREE}, ', maxAllocated = ', maxAllocated {$endif});
    needLE := true;
    anything := false;
    for i := 0 to High(FixedSizes) do
    begin
      if not Assigned(partialArenas[i]) and (allocatedByFullArenas[i] = 0) then
        continue;
      MaybeLE;
      anything := true;
      write(f, 'Size #', i, ' (', IndexToSize(i), '):');
      if allocatedByFullArenas[i] <> 0 then
        write(f, ' allocatedByFullArenas = ', allocatedByFullArenas[i]);
      if Assigned(partialArenas[i]) then
      begin
        writeln(f);
        fix := partialArenas[i];
        repeat
          writeln(f, '  partial arena: size = ', pVarHeader(fix)[-1].sizeFlags and VarSizeMask - (FixedArenaDataOffset + VarHeaderSize), ', usedSizeMinus1 = ', fix^.usedSizeMinus1, ', almostFullThreshold = ', fix^.almostFullThreshold);
          fix := fix^.next;
        until not Assigned(fix);
      end
      else if allocatedByFullArenas[i] <> 0 then
        writeln(f);
    end;
    needLE := needLE or anything;
    if nEmptyArenas <> 0 then
    begin
      MaybeLE;
      writeln(f, 'nEmptyArenas = ', nEmptyArenas);
      needLE := true;
    end;
    vOs := varOS;
    while Assigned(vOs) do
    begin
      MaybeLE;
      writeln(f, 'Var OS chunk, size ', {$ifdef HAS_SYSOSFREE} vOs^.size {$else} pVarHugeHeader(vOs)[-1].size - VarHugeManager.HeaderSize {$endif});
      p := pointer(vOs) + (VarOSChunkDataOffset + VarHeaderSize);
      repeat
        write(f, HexStr(p), ': ');
        if pVarHeader(p - VarHeaderSize)^.sizeFlags and VarSizeMask = TrailingSentinelChunkSize then
          write(f, 'trailing sentinel')
        else
          write(f, 'size = ', pVarHeader(p - VarHeaderSize)^.sizeFlags and VarSizeMask, ', ofsToOs = ', pVarHeader(p - VarHeaderSize)^.ofsToOs);
        if pVarHeader(p - VarHeaderSize)^.sizeFlags and UsedFlag <> 0 then
          write(f, ', used')
        else
        begin
          write(f, ', f r e e');
          if pVarHeader(p + pVarHeader(p - VarHeaderSize)^.sizeFlags - VarHeaderSize)^.sizeFlags and VarSizeMask <> TrailingSentinelChunkSize then
            write(f, ' (tail ', pFreeVarTail(p + pVarHeader(p - VarHeaderSize)^.sizeFlags and VarSizeMask - (VarHeaderSize + FreeVarTailSize))^.size, ')');
        end;
        if pVarHeader(p - VarHeaderSize)^.sizeFlags and PrevIsFreeFlag <> 0 then
          write(f, ', prev. is free');
        if pVarHeader(p - VarHeaderSize)^.sizeFlags and FixedArenaFlag <> 0 then
          write(f, ', fixed arena');
        writeln(f);
        if pVarHeader(p - VarHeaderSize)^.sizeFlags and VarSizeMask = TrailingSentinelChunkSize then
          break;
        p := p + pVarHeader(p - VarHeaderSize)^.sizeFlags and VarSizeMask;
        if (p < pointer(vOs) + (VarOSChunkDataOffset + VarHeaderSize)) or
          (p > pointer(vOs) + {$ifdef HAS_SYSOSFREE} vOs^.size {$else} pVarHugeHeader(vOs)[-1].size - VarHugeManager.HeaderSize {$endif}) then
        begin
          writeln(f,'ERROR: previous tail points to ',HexStr(p),' which is outside of this OS chunk!');
          break;
        end;
      until false;
      needLE := true;
      vOs := vOs^.next;
    end;
    if Assigned(freeOS1) then
    begin
      MaybeLE;
      writeln(f, 'Free OS: ', HexStr(freeOS1), ', size = ', {$ifdef HAS_SYSOSFREE} freeOS1^.size {$else} pVarHugeHeader(freeOS1)[-1].size - VarHugeManager.HeaderSize {$endif});
      needLE := true;
    end;
    DumpVarFree(varFree, 'varFree');
  {$ifndef HAS_SYSOSFREE}
    for iHugeRange := 0 to SizeInt(gs.huge.nRanges) - 1 do
    begin
      MaybeLE;
      writeln(f, 'huge.ranges[', iHugeRange, ']:');
      p := gs.huge.ranges[iHugeRange];
      repeat
        write(f, HexStr(p), ': ');
        DumpHugeSizeFlags(pVarHugeHeader(p) - 1);
        writeln(f);
        if pVarHugeHeader(p)[-1].flags and HugeLastFlag <> 0 then
          break;
        inc(p, pVarHugeHeader(p)[-1].size);
      until false;
      needLE := true;
    end;
    hf := gs.huge.freelist;
    if Assigned(hf) then
    begin
      MaybeLE;
      writeln(f, 'huge.freelist:');
      repeat
        write(f, HexStr(hf), ': ');
        DumpHugeSizeFlags(pVarHugeHeader(hf) - 1);
        writeln(f);
        hf := hf^.next;
      until not Assigned(hf);
      needLE := true;
    end;
    if Assigned(gs.huge.lastChunk) then
    begin
      MaybeLE;
      write(f, 'huge.lastChunk = ', HexStr(gs.huge.lastChunk));
      if gs.huge.lastAllocWasSbrkish then
        write(f, ', last alloc was sbrkish');
      writeln(f);
      needLE := true;
    end;
  {$endif not HAS_SYSOSFREE}
  {$ifdef FPC_HAS_FEATURE_THREADING}
    DumpVarFree(gs.varFree, 'Orphaned varFree');
    DumpToFree(incomingToFree, 'Incoming to-free');
    DumpToFree(outgoingToFree, 'Outgoing to-free');
  {$endif FPC_HAS_FEATURE_THREADING}
  end;
{$endif DEBUG_HEAP_INC}

  function HeapInc.ThreadState.ChooseFixedArenaSize(sizeIndex: SizeUint): SizeUint;
  begin
    result := MinFixedArenaSize - MinFixedArenaSize shr (FirstVarRangeP2 - FirstVarStepP2) + { Prettier fit of MinFixedArenaSize & MaxFixedArenaSize into OS chunks. }
      allocatedByFullArenas[sizeIndex] div 16; { 6.25% of memory allocated by the size. }
    if result > MaxFixedArenaSize - MaxFixedArenaSize shr (FirstVarRangeP2 - FirstVarStepP2) then
      result := MaxFixedArenaSize - MaxFixedArenaSize shr (FirstVarRangeP2 - FirstVarStepP2);
  end;

  function HeapInc.ThreadState.AllocFixed(sizeIndex: SizeUint): pointer;
  var
    size, statv: SizeUint;
    usedSizeMinus1: SizeInt;
    chunkSize: int32;
    arena2, nextArena: pFixedArena;
    arena: pFixedArena absolute result; { Shared with result to use one nonvolatile register for both. Right before setting the meaningful result, moved to volatile arena2. }
  begin
    arena := partialArenas[sizeIndex];
    if not Assigned(arena) then
    begin
    {$ifdef FPC_HAS_FEATURE_THREADING}
      if Assigned(incomingToFree) then
      begin
        FlushIncomingToFree;
        arena := partialArenas[sizeIndex];
      end;
      if not Assigned(arena) then
    {$endif FPC_HAS_FEATURE_THREADING}
      begin
        arena := emptyArenas;
        if Assigned(arena) then
        begin
          emptyArenas := arena^.next;
          dec(nEmptyArenas);
        end else
        begin
          arena := AllocVar(ChooseFixedArenaSize(sizeIndex), High(SizeUint));
          if not Assigned(arena) then
            exit; { (nil) as arena is mapped to result. }
          { Size index is used to determine if the arena requires reformatting. Set a purposely mismatching value for freshly allocated arena. }
          arena^.sizeIndex := uint16(-1);
        end;
        { Reset the freelist for locality regardless of matching sizeIndex. }
        arena^.firstFreeChunk := nil;
        arena^.usedSizeMinus1 := uint32(-1);
        if arena^.sizeIndex <> uint16(sizeIndex) then { ...but maybe skip full formatting. }
        begin
          chunkSize := IndexToSize(sizeIndex);
          arena^.chunkSize := chunkSize;
          inc(chunkSize, chunkSize);
          arena^.almostFullThreshold := pVarHeader(arena)[-1].sizeFlags and VarSizeMask - uint32(chunkSize) - (VarHeaderSize + FixedArenaDataOffset); { available space - 2 * chunk size. }
          arena^.sizeIndex := sizeIndex;
        end;

        { Add arena to partialArenas[sizeIndex], which is nil. Careful: AllocVar above should not call FlushIncomingToFree, or this assumption might be violated. }
        arena^.prev := nil;
        arena^.next := nil;
        partialArenas[sizeIndex] := arena;
      end;
    end;

    size := arena^.chunkSize;
    inc(used, size);

    { arena from partialArenas has either free chunk or free unformatted space for a new chunk. }
    usedSizeMinus1 := int32(arena^.usedSizeMinus1);
    arena^.usedSizeMinus1 := uint32(int32(usedSizeMinus1) + int32(size));
    arena2 := arena;
    result := arena^.firstFreeChunk;
    if Assigned(result) then
    begin
      { This branch is much more likely (when compiling FPC: 9×), so comes first. }
      arena2^.firstFreeChunk := pFreeChunk(result)^.next;
      if int32(usedSizeMinus1) < int32(arena2^.almostFullThreshold) then { Arena is still not full? Uses usedSizeMinus1 value before adding size, as assumed by almostFullThreshold. }
        exit;
    end else
    begin
      { Freelist is empty, so “formattedSize” = usedSizeMinus1 + 1. This “+ 1” is folded into constants. }
      result := pointer(arena2) + (FixedArenaDataOffset + CommonHeaderSize + 1) + usedSizeMinus1;
      { Here, “div FixedChunkOffsetDivisor” must be an (exact) signed division, but h is 16-bit and 32-bit arithmetics is used providing extra sign bits, so everything works without explicit SAR. }
      pCommonHeader(result - CommonHeaderSize)^.h := uint16(uint32(-int32(usedSizeMinus1) - (1 + 2 * FixedChunkOffsetDivisor)) div FixedChunkOffsetDivisor);
      if int32(usedSizeMinus1) < int32(arena2^.almostFullThreshold) then { Arena is still not full? }
        exit;
    end;

    { Arena became full. This is unlikely, so instead of the “if”, the check is duplicated in both branches above. (Saves a jump from the “then” branch above.) }
    { Btw, sizeIndex could be re-read from arena2^.sizeIndex, but presently its register lives during the entire SysGetMem anyway }
    inc(allocatedByFullArenas[sizeIndex], pVarHeader(arena2)[-1].sizeFlags and VarSizeMask);
    { Remove arena from partialArenas[sizeIndex]. (It was first.) }
    nextArena := arena2^.next;
    partialArenas[sizeIndex] := nextArena;
    if Assigned(nextArena) then
      nextArena^.prev := nil;
    { And since this is unlikely, it won’t hurt to update maxUsed (unlike doing it in the common path). }
    statv := used + {$ifdef HAS_SYSOSFREE} gs.hugeUsed {$else} gs.huge.used {$endif};
    if statv > maxUsed then
      maxUsed := statv;
  end;

  function HeapInc.ThreadState.FreeFixed(p: pointer; h: SizeInt {$ifdef FPC_HAS_FEATURE_THREADING}; mayBeCrossThread: boolean {$endif}): SizeUint;
  var
    sizeIndex: SizeUint;
    usedSizeMinus1: int32;
    arena, prevArena, nextArena: pFixedArena;
  begin
    arena := p - (FixedArenaDataOffset + CommonHeaderSize - 2 * FixedChunkOffsetDivisor) + h * FixedChunkOffsetDivisor;

  {$ifdef FPC_HAS_FEATURE_THREADING}
    { This can be checked without blocking; <arena>.threadState can only change from one value not equal to @self to another value not equal to @self.
      Due to how FPC code generator works, placing the = branch first saves a register, allowing “arena” register to be volatile.
      (And also usually saves a taken jump that would otherwise jump over the PushOutgoingToFree branch.) }
    if not mayBeCrossThread or (pVarOSChunk(pointer(arena) + pVarHeader(arena)[-1].ofsToOs)^.threadState = @self) then
    begin
  {$endif FPC_HAS_FEATURE_THREADING}

      pFreeChunk(p)^.next := arena^.firstFreeChunk;
      arena^.firstFreeChunk := p;
      result := arena^.chunkSize;
      dec(used, result);

      usedSizeMinus1 := int32(arena^.usedSizeMinus1) - int32(result);
      arena^.usedSizeMinus1 := uint32(usedSizeMinus1);
      dec(result, CommonHeaderSize);

      { “(usedSizeMinus1 = -1) or (usedSizeMinus1 >= arena^.almostFullThreshold)” as 1 comparison. }
      if uint32(usedSizeMinus1) >= arena^.almostFullThreshold then
      begin
        sizeIndex := arena^.sizeIndex;
        if usedSizeMinus1 <> -1 then
        begin
          dec(allocatedByFullArenas[sizeIndex], pVarHeader(arena)[-1].sizeFlags and VarSizeMask);
          { Add arena to partialArenas[sizeIndex]. }
          nextArena := partialArenas[sizeIndex];
          arena^.prev := nil;
          arena^.next := nextArena;
          if Assigned(nextArena) then
            nextArena^.prev := arena;
          partialArenas[sizeIndex] := arena;
        end else
        begin
          { Remove arena from partialArenas[sizeIndex], add to emptyArenas (maybe). }
          prevArena := arena^.prev;
          nextArena := arena^.next;
          if Assigned(prevArena) then
            prevArena^.next := nextArena
          else
            partialArenas[sizeIndex] := nextArena;
          if Assigned(nextArena) then
            nextArena^.prev := prevArena;

          if nEmptyArenas < MaxKeptFixedArenas then
          begin
            arena^.next := emptyArenas;
            emptyArenas := arena;
            inc(nEmptyArenas);
          end else
          begin
            FreeVar(arena);
          {$ifdef FPC_HAS_FEATURE_THREADING}
            if mayBeCrossThread and Assigned(incomingToFree) then
              FlushIncomingToFree; { To occasionally call this on mass freeing... }
          {$endif FPC_HAS_FEATURE_THREADING}
          end;
        end;
      end;
  {$ifdef FPC_HAS_FEATURE_THREADING}
    end else
      result := PushOutgoingToFree(p, pFixedArena(p + SizeInt(int16(pCommonHeader(p - CommonHeaderSize)^.h)) * FixedChunkOffsetDivisor - (FixedArenaDataOffset + CommonHeaderSize - 2 * FixedChunkOffsetDivisor))^.chunkSize) - CommonHeaderSize;
  {$endif FPC_HAS_FEATURE_THREADING}
  end;

  procedure HeapInc.ThreadState.FreeEmptyArenas;
  var
    arena: pFixedArena;
  begin
    while nEmptyArenas > 0 do
    begin
      arena := emptyArenas;
      emptyArenas := arena^.next;
      dec(nEmptyArenas);
      FreeVar(arena);
    end;
  end;

  procedure HeapInc.ThreadState.ReplaceFreeOS1(&with: pVarOSChunk);
  begin
    if Assigned(freeOS1) then
    begin
    {$ifdef HAS_SYSOSFREE}
      dec(allocated, freeOS1^.size);
      SysOSFree(freeOS1, freeOS1^.size);
    {$else HAS_SYSOSFREE}
      gs.huge.Free(freeOS1, false);
    {$endif HAS_SYSOSFREE}
    end;
    freeOS1 := &with;
  end;

  procedure HeapInc.ThreadState.Poison;
  begin
    FillChar(partialArenas, sizeof(partialArenas), 0);
    poisoned := true;
  end;

  function HeapInc.ThreadState.AllocateOSChunk(minSize: SizeUint): pVarOSChunk;
  var
    query, maxSize {$ifdef HAS_SYSOSFREE}, prevQuery, statv {$endif}: SizeUint;
  begin
    query := used div 16 + minSize div 2; { Base: 6.25% of the memory used, so if GrowHeapSize2 = 1 Mb, 1 Mb OS allocations start at 16 Mb used. }
    { If GrowHeapSize2 is (large) power of 2, make it reach SysOSAlloc inside gs.huge.Alloc instead. }
    maxSize := GrowHeapSize2 {$ifndef HAS_SYSOSFREE} - VarHugeManager.HeaderSize and SizeUint(-SizeInt(GrowHeapSize2 >= VarHugeManager.HeaderSize)) {$endif};
    if query > maxSize then { Limit by maxSize (around GrowHeapSize2). }
      query := maxSize;
    if query < minSize then { But of course allocate at least the amount requested. Also triggers if maxSize was smaller than minSize. }
      query := minSize;
  {$ifdef HAS_SYSOSFREE}
    query := (query + (SysOSAllocQuant - 1)) and SizeUint(-SysOSAllocQuant);
    repeat
      result := SysOSAlloc(query);
      if Assigned(result) then break;
      prevQuery := query;

      { Try to gradually decrease query size. }
      query := (prevQuery div 2 + (SysOSAllocQuant - 1)) and SizeUint(-SysOSAllocQuant);
      if (query < prevQuery) and (query >= minSize) then continue;

      { Try quantized minSize. }
      query := (minSize + (SysOSAllocQuant - 1)) and SizeUint(-SysOSAllocQuant);
      if query < prevQuery then continue;

      { Last chance: try exactly minSize. }
      query := minSize;
      if query >= prevQuery then exit(AllocFailed); { Even minSize was already tried. :( }
    until false;
    result^.size := query;
    statv := allocated + query;
    allocated := statv;
    inc(statv, gs.hugeUsed);
    if statv > maxAllocated then
      maxAllocated := statv;
  {$else HAS_SYSOSFREE}
    if query < SysOSAllocQuant - VarHugeManager.HeaderSize then { otherwise first chunks will allocate VarHugeManager.Quant which is a bit too small for them. }
      query := SysOSAllocQuant - VarHugeManager.HeaderSize;
    result := gs.huge.Alloc(query, minSize, false);
  {$endif HAS_SYSOSFREE}
  end;

  function HeapInc.ThreadState.AllocVar(size: SizeUint; isArenaMask: SizeUint): pointer;
  const
    OSChunkTag = 1; { Save a register by sharing fv and osChunk. }
  var
    fv: pFreeVarChunk absolute result;
    osChunk: pVarOSChunk absolute result; { Tagged with bottom 1 (OSChunkTag) when still need to distinguish from fv. }
    tailFv: pFreeVarChunk;
    osNext: pVarOSChunk;
    binIndex, vSize, statv, fvSize: SizeUint;
  begin
    { Search varFree for (roughly) smallest chunk ≥ size. }
    binIndex := VarSizeToBinIndex(size + VarHeaderSize, true);
    { Round the size up to the bin size.
      Can do without that, but not doing that will often mean the inability to reuse the hole for the same size because varFree rounds up for searches and down for additions. }
    size := BinIndexToVarSize(binIndex);
    repeat { break = found fv or osChunk. }
      fv := varFree.Find(binIndex);
      if Assigned(fv) then
        break;

      { If allocating arena, try to allocate less than requested, within arena size limitations. }
      if uint32(binIndex) and uint32(isArenaMask) > MinArenaBinIndex then
      begin
        fv := varFree.FindSmaller(binIndex);
        if Assigned(fv) and (fv^.binIndex >= MinArenaBinIndex) then
        begin
          size := pVarHeader(fv)[-1].sizeFlags; { Use the entire chunk. Flags must be 0. }
          break;
        end;
      end;

      { Try reusing empty OS chunk. }
      osChunk := freeOS1;
      if Assigned(osChunk) and ((VarOSChunkDataOffset + VarHeaderSize {sentinel}) + size <= {$ifdef HAS_SYSOSFREE} osChunk^.size {$else} SizeUint(pVarHugeHeader(osChunk)[-1].size - VarHugeManager.HeaderSize) {$endif}) then
      begin
        freeOS1 := nil;
        inc(pointer(osChunk), OSChunkTag); { Tag with bottom 1 to distinguish from fv. }
        break;
      end; { osChunk can be nonzero at this point, harmless. }

      { If there are empty arenas, free them and retry. }
      if nEmptyArenas > 0 then
      begin
        FreeEmptyArenas;
        continue;
      end;

      { Allocations after FinalizeHeap end up here. This is good timing (aka the last chance) to check this case. }
      if poisoned then
        RunError(204);

    {$ifdef FPC_HAS_FEATURE_THREADING}
      { Try reusing an orphaned chunk. }
      fv := gs.varFree.Find(binIndex); { Preliminary search without blocking, assuming varFree.Find doesn’t do anything that can go wrong. }
      if Assigned(fv) then
      begin
        EnterCriticalSection(gs.lock);
        fv := gs.varFree.Find(binIndex); { True search. }
        if Assigned(fv) then
          AdoptVarOwner(fv); { Moves fv to own varFree. }
        LeaveCriticalSection(gs.lock);
        if Assigned(fv) then
          break;
      end;
    {$endif FPC_HAS_FEATURE_THREADING}

      osChunk := AllocateOSChunk((VarOSChunkDataOffset + VarHeaderSize {sentinel}) + size);
      if Assigned(osChunk) then
      begin
        inc(pointer(osChunk), OSChunkTag); { Tag with bottom 1 to distinguish from fv. }
        break;
      end;
      exit; { (nil) as fv is nil and mapped to result. }
    until false;
    if PtrUint(osChunk) and OSChunkTag <> 0 then
    begin
      dec(pointer(osChunk), OSChunkTag);
    {$ifdef FPC_HAS_FEATURE_THREADING}
      osChunk^.threadState := @self;
    {$endif}

      { Add osChunk to varOS. }
      osNext := varOS;
      osChunk^.prev := nil;
      osChunk^.next := osNext;
      if Assigned(osNext) then
        osNext^.prev := osChunk;
      varOS := osChunk;

      { Format new free var chunk spanning the entire osChunk... }
      fvSize := uint32(uint32({$ifdef HAS_SYSOSFREE} osChunk^.size {$else} pVarHugeHeader(osChunk)[-1].size - VarHugeManager.HeaderSize {$endif}) - (VarOSChunkDataOffset + VarHeaderSize {sentinel})) and VarSizeMask;
      fv := pointer(osChunk) + (VarOSChunkDataOffset + VarHeaderSize); { Explicitly shares the register with osChunk and result. }
      pVarHeader(result - VarHeaderSize)^.ofsToOs := -(VarOSChunkDataOffset + VarHeaderSize);
      pVarHeader(result - VarHeaderSize)^.sizeFlags := fvSize;
      { ...and a permanently used sentinel chunk after it. FreeVarTail and sentinel’s ofsToOs are not used so can remain garbage. }
      pVarHeader(result + fvSize - VarHeaderSize)^.sizeFlags := TrailingSentinelChunkSize + UsedFlag + PrevIsFreeFlag;
    end else
      varFree.Remove(fv);

    { Result will be allocated at the beginning of fv; maybe format the remainder and add it back to varFree. }
    vSize := pVarHeader(fv)[-1].sizeFlags - size; { All fv flags must be 0. }
    { Allow over-allocating arenas by up to MaxArenaOverallocation. }
    if vSize >= MinAnyVarChunkSize + (MaxArenaOverallocation and -VarSizeQuant + VarSizeQuant - MinAnyVarChunkSize) and isArenaMask then
    begin
      tailFv := result + size; { fv (result) = allocated block, tailFv = remainder. }
      pVarHeader(pointer(tailFv) - VarHeaderSize)^.ofsToOs := pVarHeader(result - VarHeaderSize)^.ofsToOs - int32(size);
      pVarHeader(pointer(tailFv) - VarHeaderSize)^.sizeFlags := vSize;
      { Chunk to the right retains its PrevFreeFlag. }
      pFreeVarTail(pointer(tailFv) + vSize - (VarHeaderSize + FreeVarTailSize))^.size := vSize;
      if vSize >= MinSearchableVarChunkSize then
        varFree.Add(tailFv, vSize);
    end else
    begin
      { Use the entire chunk. }
      inc(size, vSize);
      dec(pVarHeader(result + size - VarHeaderSize)^.sizeFlags, PrevIsFreeFlag);
    end;
    pVarHeader(result - VarHeaderSize)^.sizeFlags := uint32(size) + UsedFlag;

    inc(used, size); { Speculate not an arena. }
    if uint32(isArenaMask) <> 0 then
    begin
      dec(used, size); { Arenas aren’t counted in “used” directly. }
      inc(pVarHeader(result)[-1].sizeFlags, FixedArenaFlag);
    end;

    { Update maxUsed regardless. }
    statv := used + {$ifdef HAS_SYSOSFREE} gs.hugeUsed {$else} gs.huge.used {$endif};
    if statv > maxUsed then
      maxUsed := statv;
  end;

  function HeapInc.ThreadState.FreeVar(p: pointer): SizeUint;
  var
    fSizeFlags, nextSizeFlags, prevSize: SizeUint;
    osChunk, osPrev, osNext: pVarOSChunk;
    nx: pointer;
  begin
  {$ifdef FPC_HAS_FEATURE_THREADING}
    if pVarOSChunk(p + pVarHeader(p - VarHeaderSize)^.ofsToOs)^.threadState <> @self then
      exit(PushOutgoingToFree(p, pVarHeader(p - VarHeaderSize)^.sizeFlags and VarSizeMask) - VarHeaderSize);
  {$endif FPC_HAS_FEATURE_THREADING}

    fSizeFlags := pVarHeader(p - VarHeaderSize)^.sizeFlags;
    result := fSizeFlags;
    dec(fSizeFlags, UsedFlag);
    result := result and SizeUint(-VarSizeQuant);
    dec(SizeInt(used), SizeInt(result)); { Speculate not an arena. }
    if fSizeFlags and FixedArenaFlag <> 0 then
    begin
      inc(SizeInt(used), SizeInt(result)); { Cancel dec(used, result). }
      dec(fSizeFlags, FixedArenaFlag);
    end;

    { If next/prev are free, remove them from varFree and merge with f — (f)uture (f)ree chunk that starts at p and has fSizeFlags. }
    nextSizeFlags := pVarHeader(p + result - VarHeaderSize)^.sizeFlags;
    if nextSizeFlags and UsedFlag = 0 then
    begin
      inc(fSizeFlags, nextSizeFlags); { All next flags must be 0. }
      if uint32(nextSizeFlags) >= MinSearchableVarChunkSize then
        varFree.Remove(p + result);
      { Chunk to the right retains its PrevFreeFlag. }
    end;

    if fSizeFlags and PrevIsFreeFlag <> 0 then
    begin
      prevSize := pFreeVarTail(p - (VarHeaderSize + FreeVarTailSize))^.size;
      dec(p, prevSize);
      fSizeFlags := fSizeFlags - PrevIsFreeFlag + prevSize;
      if uint32(prevSize) >= MinSearchableVarChunkSize then
        varFree.Remove(p);
    end; { fSizeFlags no longer has any flags. }

    { Turn p into a free chunk and add it back to varFree...
      unless it spans the entire OS chunk, in which case instead move the chunk from varOS to freeOS1. }
    nx := p + fSizeFlags;
    if (pVarHeader(p - VarHeaderSize)^.ofsToOs <> -(VarOSChunkDataOffset + VarHeaderSize)) or (pVarHeader(nx - VarHeaderSize)^.sizeFlags and VarSizeMask <> TrailingSentinelChunkSize) then
    begin
      pVarHeader(p - VarHeaderSize)^.sizeFlags := fSizeFlags;
      pVarHeader(nx - VarHeaderSize)^.sizeFlags := pVarHeader(nx - VarHeaderSize)^.sizeFlags or PrevIsFreeFlag; { Could have it already. }
      pFreeVarTail(nx - (VarHeaderSize + FreeVarTailSize))^.size := fSizeFlags;
      varFree.Add(p, fSizeFlags);
    end else
    begin
      osChunk := p - (VarOSChunkDataOffset + VarHeaderSize);

      { Remove osChunk from varOS. }
      osPrev := osChunk^.prev;
      osNext := osChunk^.next;
      if Assigned(osPrev) then
        osPrev^.next := osNext
      else
        varOS := osNext;
      if Assigned(osNext) then
        osNext^.prev := osPrev;

      ReplaceFreeOS1(osChunk); { Move to freeOS1, discarding old freeOS1. }
    end;
    dec(result, VarHeaderSize);
  end;

  function HeapInc.ThreadState.TryResizeVar(p: pointer; size: SizeUint): pointer;
  var
    ar: pointer absolute result;
    fv, fp, nx: pointer;
    arSizeFlags, prevSize2, maxFv, minFragment, moveSize, nextSizeFlags, nextSizeFlags2: uint32;
    prevSize, binIndex, oldpsize, fSize, statv: SizeUint;
  {$ifdef FPC_HAS_FEATURE_THREADING}
    pts: ^pThreadState;
  {$endif FPC_HAS_FEATURE_THREADING}
  begin
    result := nil;
    if (size > High(int32) and SizeUint(-SysOSAllocQuant)) { Prevents overflow on adding headers and allows uint32(size) to tune for x64. }
      or (size <= MaxFixedChunkSize - CommonHeaderSize) { Always downsize to fixed. }
    then
      exit;

  {$ifdef FPC_HAS_FEATURE_THREADING}
    pts := @pVarOSChunk(p + pVarHeader(p - VarHeaderSize)^.ofsToOs)^.threadState;
    if pts^ <> @self then
    begin
      if Assigned(pts^) then { Pretest to avoid acquiring the lock. }
        exit;
      EnterCriticalSection(gs.lock);
      if Assigned(pts^) then
      begin
        LeaveCriticalSection(gs.lock);
        exit;
      end;
      AdoptVarOwner(p); { ...And continue! }
      LeaveCriticalSection(gs.lock);
    end;
  {$endif FPC_HAS_FEATURE_THREADING}

    { Round the size up, but only if supported by VarSizeToBinIndex: chunks can be reallocated to the sizes larger than MaxVarChunkSize. }
    size := uint32(uint32(size) + (VarHeaderSize + VarSizeQuant - 1)) and uint32(-VarSizeQuant); { If size ≤ MaxVarChunkSize, this is redundant, but probably not worse than a jump over the “else” branch. }
    if uint32(size) <= MaxVarChunkSize then
    begin
      binIndex := VarSizeToBinIndex(size, true);
      size := BinIndexToVarSize(binIndex);
    end;

    { ar + arSizeFlags (from “around”) is the chunk made from p and its adjacent free chunks. }
    ar := p;
    arSizeFlags := pVarHeader(ar - VarHeaderSize)^.sizeFlags;

    nextSizeFlags := pVarHeader(ar + arSizeFlags and VarSizeMask - VarHeaderSize)^.sizeFlags;
    if nextSizeFlags and UsedFlag = 0 then
      inc(arSizeFlags, nextSizeFlags);

    if arSizeFlags and PrevIsFreeFlag <> 0 then
    begin
      prevSize := pFreeVarTail(ar - (VarHeaderSize + FreeVarTailSize))^.size;
      dec(ar, prevSize);
      inc(arSizeFlags, prevSize);
    end;

    if uint32(size) > uint32(arSizeFlags) then { “ar” has no way to fit the new chunk. }
      exit(nil);

    { Check if there is a better place... }
    maxFv := uint32(arSizeFlags) div 4 * 3;
    if (uint32(size) <= MaxVarChunkSize) and (uint32(size) < maxFv) then { Pretest the condition on a “CONSIDERABLY” better fv below, maybe it’s not going to happen no matter what. }
    begin
      fv := varFree.Find(binIndex);
      if Assigned(fv)
        { fv may be one of the chunks around; in this case, ignore it. Checked as unsigned(fv - ar) < arSize. }
        and (PtrUint(PtrInt(PtrUint(fv)) - PtrInt(PtrUint(ar))) >= arSizeFlags) { Logically “arSizeFlags and VarSizeMask”. }
        { To justify moving FAR, better place should be CONSIDERABLY better: say, <75% of the ar. }
        and (pVarHeader(fv)[-1].sizeFlags < maxFv) { Ignore masking, this is a rough check anyway. }
      then
        exit(nil);
    end;

    { So p will be placed inside “ar” after all. It is either moved to the beginning of “ar” or stays in place.

      There might be no choice but to move: reallocating A in
      [free 1,000][A 1,000][free 1,000]
      to 2,500 bytes has to move, resulting in
      [A 2,500][free 500].

      But if there is a choice, moving might be or not be worth it. If we have
      [free 5,000][A 1,000][free 5,000]
      then moving will give
      [A 1,000][free 10,000]
      and that’s the point — [free 10,000] is better than 2 × [free 5,000]. But if we have
      [free 64][A 1,000][free 9,936]
      then moving for the sake of defragmenting these 64 bytes is definitely a waste of time.

      So if there is a choice, moving is performed if fragments on BOTH sides are larger than 1/8 (12.5%) of the (new) size. }

    oldpsize := pVarHeader(p)[-1].sizeFlags and VarSizeMask;
    if arSizeFlags and PrevIsFreeFlag <> 0 then
    begin
      prevSize2 := pFreeVarTail(p - (VarHeaderSize + FreeVarTailSize))^.size;
      { Consider (not) moving... }
      dec(arSizeFlags, prevSize2); { Temporarily (or not) remove prevSize from arSizeFlags. This corresponds to the size available without moving. }
      minFragment := uint32(size) div 8;
      if (arSizeFlags < uint32(size)) { Size does not fit without moving? }
        or (uint32(prevSize2) >= minFragment) and (uint32(uint32(arSizeFlags) - uint32(size)) >= minFragment) { There are large enough fragments on both sides? }
      then
      begin
        inc(arSizeFlags, prevSize2 - PrevIsFreeFlag); { Add prevSize back, and remove PrevIsFreeFlag. }
        if prevSize2 >= MinSearchableVarChunkSize then
          varFree.Remove(ar);
        moveSize := oldpsize;
        if uint32(size) < moveSize then
          moveSize := size;
        { Might overwrite old p header, so must use oldpsize from now on.
          Otherwise is safe: won’t overwrite the header of the free chunk after p, won’t be performed in the no-op case. }
        Move(p^, ar^, uint32(moveSize - VarHeaderSize));
      end else
        { Not moving; finish the removal of the previous chunk from “ar”. arSizeFlags is already decreased by prevSize, and keeps PrevIsFreeFlag. }
        ar := p; { Same as inc(ar, prevSize2). }
    end;

    if (uint32(size) = uint32(oldpsize)) and (ar = p) then
      { TryResizeVar was a no-op, and with some explicit efforts we managed to write nothing by this point,
        so we use our last chance to get out. }
      exit;

    { Remove the free chunk after p. }
    nextSizeFlags2 := pVarHeader(p + oldpsize - VarHeaderSize)^.sizeFlags;
    if (nextSizeFlags2 and UsedFlag = 0) and (nextSizeFlags2 >= MinSearchableVarChunkSize) then
      varFree.Remove(p + oldpsize);
    dec(used, oldpsize);

    { Format the free chunk after ar, or its absence. }
    fSize := uint32(arSizeFlags - uint32(size)) and VarSizeMask;
    if uint32(fSize) >= MinAnyVarChunkSize then
    begin
      dec(arSizeFlags, uint32(fSize));
      fp := ar + size;
      pVarHeader(fp)[-1].ofsToOs := pVarHeader(ar)[-1].ofsToOs - int32(size);
      pVarHeader(fp)[-1].sizeFlags := fSize;
      nx := fp + fSize;
      pFreeVarTail(nx - (VarHeaderSize + FreeVarTailSize))^.size := fSize;
      pVarHeader(nx - VarHeaderSize)^.sizeFlags := pVarHeader(nx - VarHeaderSize)^.sizeFlags or PrevIsFreeFlag; { May have had it already. }
      if uint32(fSize) >= MinSearchableVarChunkSize then
        varFree.Add(fp, fSize);
    end else
      pVarHeader(ar + arSizeFlags and VarSizeMask)[-1].sizeFlags := pVarHeader(ar + arSizeFlags and VarSizeMask)[-1].sizeFlags and uint32(not PrevIsFreeFlag); { May not have had it already. }
    pVarHeader(ar)[-1].sizeFlags := arSizeFlags;

    statv := used + arSizeFlags and VarSizeMask;
    used := statv;
    inc(statv, {$ifdef HAS_SYSOSFREE} gs.hugeUsed {$else} gs.huge.used {$endif});
    if statv > maxUsed then
      maxUsed := statv;
  end;

{$ifdef HAS_SYSOSFREE}
  class function HeapInc.ThreadState.AddToHugeUsed(delta: SizeInt): SizeUint;
  begin
  {$if not defined(FPC_HAS_FEATURE_THREADING)}
    result := SizeUint(SizeInt(gs.hugeUsed) + delta);
    gs.hugeUsed := result;
  {$elseif not defined(VER3_2)}
    result := AtomicIncrement(SizeInt(gs.hugeUsed), delta);
  {$elseif sizeof(SizeInt) = sizeof(int64)}
    result := SizeUint(delta + InterlockedExchangeAdd64(SizeInt(gs.hugeUsed), delta));
  {$else}
    result := SizeUint(delta + InterlockedExchangeAdd(SizeInt(gs.hugeUsed), delta));
  {$endif}
  end;
{$endif HAS_SYSOSFREE}

  function HeapInc.ThreadState.AllocHuge(size: SizeUint): pointer;
{$ifdef HAS_SYSOSFREE}
  begin
    result := nil;
    if size < SizeUint(-(HugeChunkDataOffset + SysOSAllocQuant - 1)) then { Won’t overflow. }
    begin
      size := (size + (HugeChunkDataOffset + SysOSAllocQuant - 1)) and SizeUint(-SysOSAllocQuant);
      result := SysOSAlloc(size);
    end;
    if not Assigned(result) then
      exit(AllocFailed);
    pHugeChunk(result)^.size := size;
    pVarHeader(result + HugeChunkDataOffset)[-1].sizeFlags := 1; { See the comment on CommonHeader. }
    inc(result, HugeChunkDataOffset);
    UpdateMaxStats(AddToHugeUsed(size));
  end;
{$else HAS_SYSOSFREE}
  begin
    result := gs.huge.Alloc(size, size, true);
    UpdateMaxStats(gs.huge.used);
  end;
{$endif HAS_SYSOSFREE}

  function HeapInc.ThreadState.FreeHuge(p: pointer): SizeUint;
  begin
  {$ifdef HAS_SYSOSFREE}
    dec(p, HugeChunkDataOffset);
    result := pHugeChunk(p)^.size;
    AddToHugeUsed(-SizeInt(result));
    SysOSFree(p, result);
    dec(result, HugeChunkDataOffset);
  {$else}
    result := gs.huge.Free(p, true);
  {$endif}
  end;

  function HeapInc.ThreadState.TryResizeHuge(p: pointer; size: SizeUint): pointer;
{$ifdef HAS_SYSOSFREE}
  var
    oldSize: SizeUint;
  begin
    if (size >= SizeUint(-(HugeChunkDataOffset + SysOSAllocQuant - 1))) or { Will overflow. }
      (size < (SysOSAllocQuant - HugeChunkDataOffset) div 4 * 3) { Limit on shrinking huge chunks. }
    then
      exit(nil);
    size := (size + (HugeChunkDataOffset + SysOSAllocQuant - 1)) and SizeUint(-SysOSAllocQuant);
    oldSize := pHugeChunk(p - HugeChunkDataOffset)^.size;
    if size = oldSize then
      exit(p);
  {$ifdef FPC_SYSTEM_HAS_SYSOSREALLOC}
    result := SysOSRealloc(p - HugeChunkDataOffset, oldSize, size);
    if Assigned(result) then
    begin
      UpdateMaxStats(AddToHugeUsed(SizeInt(size) - SizeInt(oldSize)));
      pHugeChunk(result)^.size := size;
      inc(result, HugeChunkDataOffset);
    end;
  {$else FPC_SYSTEM_HAS_SYSOSREALLOC}
    result := nil; { Just don’t. Note shrinking 20 Mb to 19 will require temporary 39 because of this. }
  {$endif FPC_SYSTEM_HAS_SYSOSREALLOC}
  end;
{$else HAS_SYSOSFREE}
  begin
    if size < (VarHugeManager.Quant - VarHugeManager.HeaderSize) div 4 * 3 then { Limit on shrinking huge chunks. }
      exit(nil);
    result := gs.huge.TryResize(p, size);
    UpdateMaxStats(gs.huge.used);
  end;
{$endif HAS_SYSOSFREE}

  procedure HeapInc.ThreadState.UpdateMaxStats(hugeUsed: SizeUint);
  var
    statv: SizeUint;
  begin
    statv := used + hugeUsed;
    if statv > maxUsed then
      maxUsed := statv;
  {$ifdef HAS_SYSOSFREE}
    statv := allocated + hugeUsed;
    if statv > maxAllocated then
      maxAllocated := statv;
  {$endif HAS_SYSOSFREE}
  end;

{$ifdef FPC_HAS_FEATURE_THREADING}
  procedure HeapInc.ThreadState.FreeToFreeList(tf: pFreeChunk);
  var
    nx: pFreeChunk;
    h: SizeInt;
  begin
    while Assigned(tf) do
    begin
    {$ifndef HEAP_INC_CPU_GENERATES_DEPENDENCY_BARRIERS} ReadDependencyBarrier; {$endif} { Read tf^.next after tf. }
      nx := tf^.next;
      { To-free chunk can’t be huge.
        Careful: when orphaning from DoneHeapProcessWide, this function is assumed to work from another thread, so SysFreeMem can’t be used as it works with thisTs.
        (As a bonus, not using SysFreeMem is faster.) }
      h := int16(pCommonHeader(pointer(tf) - CommonHeaderSize)^.h);
      if IsFixedHeader(uint16(h)) then
        FreeFixed(tf, h, false)
      else
        FreeVar(tf);
      tf := nx;
    end;
  end;

  procedure HeapInc.ThreadState.FlushIncomingToFree;
  begin
    FreeToFreeList({$ifdef VER3_2} InterlockedExchange {$else} AtomicExchange {$endif} (incomingToFree, nil));
  end;

  function HeapInc.ThreadState.PushOutgoingToFree(p: pointer; size: SizeUint): SizeUint;
  begin
    inc(outgoingToFreeBytes, size);
    pFreeChunk(p)^.next := outgoingToFree;
    outgoingToFree := p;
    if outgoingToFreeBytes > MaxOutgoingToFreeBytes then
    begin
      FlushOutgoingToFree;
      if Assigned(incomingToFree) then { Note it is crucial for certain cases like mass freeing of dead workers data... }
        FlushIncomingToFree;
    end;
    result := size;
  end;

  procedure HeapInc.ThreadState.FlushOutgoingToFree;
  var
    startingOrphanedThreadCounter: uint32;
    iTh: SizeUint;
    nx: pFreeChunk;
    batch: OutgoingToFreeBatch;
  begin
    { Scan outgoingToFree list and analyze threadState pointers without taking gs.lock yet.
      They can be unstable if the corresponding thread dies in the meantime (or the chunk is adopted by someone else),
      so we can’t access them, but we can compare the pointers themselves.
      Collect items with seemingly identical threadStates into “batch”.
      ↑ All of the above is what CollectOutgoingToFreeBatch does.

      Then take gs.lock. If no threads have died in the meantime, nonzero threadStates must still be valid, so push batched sublists into corresponding incomingToFrees.
      If any threads died, revert and retry. }

    outgoingToFreeBytes := 0; { In the end, outgoingToFree will be fully drained, and the process of draining doesn’t need the byte counter, so zero right away. }
    repeat { FlushOutgoingToFree is supposedly always prefaced with a check for non-empty outgoingToFree. }
      startingOrphanedThreadCounter := gs.orphanedThreadCounter;
      { Orphan increments orphanedThreadCounter after zeroing threadStates. Ensure zeroed threadStates reach us if we see the corresponding gs.orphanedThreadCounter value. }
    {$ifndef HEAP_INC_X86ISH_MEMORY_MODEL} ReadBarrier; {$endif}
      CollectOutgoingToFreeBatch(batch);

      EnterCriticalSection(gs.lock);
      iTh := 0;
      if gs.orphanedThreadCounter = startingOrphanedThreadCounter then { No thread died during CollectOutgoingToFreeBatch, so nonzero threadStates must be valid. }
        while iTh < batch.nThreads do
        begin
          { Push (first[iTh], last[iTh]) into threadStates[iTh]^.incomingToFree. }
          repeat
            nx := batch.threadStates[iTh]^.incomingToFree;
            batch.last[iTh]^.next := nx;
          {$ifndef HEAP_INC_ATOMICS_GENERATE_BARRIERS} WriteBarrier; {$endif} { Write threadStates[iTh]^.incomingToFree after last[iTh]^.next. }
          until {$ifdef VER3_2} InterlockedCompareExchange {$else} AtomicCmpExchange {$endif} (batch.threadStates[iTh]^.incomingToFree, batch.first[iTh], nx) = nx;
          inc(iTh);
        end;
      { If there was also a supposedly orphaned chunk, recheck it wasn’t adopted by anyone in the meantime.
        Even the above loop could somehow recheck every thread instead of giving up on any death rumors... }
      if Assigned(batch.orphanedVOs) and not Assigned(batch.orphanedVOs^.threadState) then
        AdoptVarOwner(pointer(batch.orphanedVOs) + (VarOSChunkDataOffset + VarHeaderSize));
      LeaveCriticalSection(gs.lock);

      { Revert by pushing back to outgoingToFree. If the above loop was performed, iTh = batch.nThreads, disabling this. }
      while iTh < batch.nThreads do
      begin
        batch.last[iTh]^.next := outgoingToFree;
        outgoingToFree := batch.first[iTh];
        inc(iTh);
      end;
    until not Assigned(outgoingToFree);
  end;

  procedure HeapInc.ThreadState.CollectOutgoingToFreeBatch(out b: OutgoingToFreeBatch);
  const
    HighZero = High(OutgoingToFreeBatch.threadsHashtable.zero); { This does not work inside $if... }
    { Approximate log₂(sizeof(ThreadState)); this many lowest PtrUint(@ThreadState) bits are thrown away to achieve better hash quality with a single round of xorshift-multiply-shift. }
    TsSizeLog2 = 8 + {$if sizeof(pointer) > 4} 3 {$else} 2 {$endif};
  var
    curChunk: pFreeChunk;
    runTs: pThreadState;
    vc: pointer;
    h, curItem1: PtrInt;
    hash: PtrUint absolute h; { Forcibly share registers: the compiler is not smart enough and has the wrong idea about lifetimes inside the loop. }
    newTs: pThreadState absolute h;
  begin
    { Designed to be a leaf function for efficiency; that’s why even AdoptVarOwner is kept out of here. }
    b.threadsHashtable.zero[0] := 0; { RTL is compiled with -O2 by default which doesn’t include LOOPUNROLL. }
    b.threadsHashtable.zero[1] := 0;
    b.threadsHashtable.zero[2] := 0;
    b.threadsHashtable.zero[3] := 0; {$if HighZero <> 3} {$error update this} {$endif}
    b.orphanedVOs := nil;
    b.nThreads := 0;

    curItem1 := 1; { Make b.last[curItem - 1] := <garbage> a safe no-op on the first iteration. }
    curChunk := pointer(@outgoingToFree) - PtrUint(@pFreeChunk(nil)^.next); { Point to a fictive place whose curChunk^.next gives outgoingToFree on the first iteration. (In practice, points directly to @outgoingToFree.) }
    runTs := pointer(1); { Trigger vc^.threadState <> runTs on the first iteration. }
    repeat
      { Extend curItem1 and go to the next chunk. Shared among all “continue”s. Arranged no-op on the first iteration. }
      b.last[curItem1 - 1] := curChunk;
      curChunk := curChunk^.next;
      if not Assigned(curChunk) then break;

      vc := curChunk;
      h := int16(HeapInc.pCommonHeader(vc - CommonHeaderSize)^.h);
      if IsFixedHeader(uint16(h)) then
        vc := vc - (FixedArenaDataOffset + CommonHeaderSize - 2 * FixedChunkOffsetDivisor) + h * FixedChunkOffsetDivisor;
      inc(vc, pVarHeader(vc - VarHeaderSize)^.ofsToOs);
      newTs := pVarOSChunk(vc)^.threadState;
      if newTs = runTs then continue; { Fast path: while the thread state is the same, just extend curItem1. }
      runTs := newTs;

      { Thread changed. Search it in the hashtable. }
    {$push} {$q-,r-}
      hash := uint32(uint32(PtrUint(runTs) shr TsSizeLog2 xor PtrUint(runTs) shr (12 + TsSizeLog2)) * $21f0aaad); { Xorshift-multiply-shift. }
      hash := hash shr (32 - 5); { Top bits are better, and we use only 5 = log₂(length(b.threadsHashtable)) (and the multiplication was 32-bit, so 32 instead of bitsizeof(hash)). }
    {$pop}
      repeat
        hash := hash + 1;
        hash := hash and High(b.threadsHashtable.h1);
        curItem1 := b.threadsHashtable.h1[hash];
      until (curItem1 = 0) or (b.threadStates[curItem1 - 1] = runTs);
      if curItem1 > 0 then { Found new runTs. }
      begin
        b.last[curItem1 - 1]^.next := curChunk;
        continue;
      end;

      { Not found... add a new thread to the hashtable, unless runTs = nil or the capacity limit has been reached. }
      if Assigned(runTs) then
      begin
        curItem1 := b.nThreads + 1;
        if curItem1 = length(b.threadStates) + 1 then break; { No more space. :( }
        { ↑ Another option is to continue collecting chunks whose threads are present in the hashtable while keeping other chunks for later.
          This is potential O(threads²), though. }
        b.threadStates[curItem1 - 1] := runTs;
        b.first[curItem1 - 1] := curChunk;
        b.nThreads := curItem1;
        b.threadsHashtable.h1[hash] := curItem1;
        continue;
      end;

      { Orphaned chunk. Note it in batch.orphanedVOs and stop, as after adopting it some of the following chunks might automatically become ours, too. }
      b.orphanedVOs := vc;
      break; { chunk remains in outgoingToFree. }
    until false; { For “continue” performance, do not add here any conditions... }
    outgoingToFree := curChunk;
  end;

  procedure HeapInc.ThreadState.Orphan;
  var
    vOs: pVarOSChunk;
  begin
    if Assigned(outgoingToFree) then
      FlushOutgoingToFree; { Presently, might push to own incomingToFree, so must be performed first (and also does not require gs.lock). }
    if gs.lockUse <> 0 then
      EnterCriticalSection(HeapInc.gs.lock);
    if Assigned(incomingToFree) then
      FlushIncomingToFree; { Performing it under gs.lock guarantees there will be no new incomingToFree requests. }
    FreeEmptyArenas; { Has to free all empty arenas, otherwise the chunk that contains only empty arenas can leak. }

{$if defined(SUPPORT_INIT_HEAP_PROCESS_WIDE) and defined(HAS_SYSOSFREE)}
    { Remove from gs.threads, if present. }
    if Assigned(prev) then
      prev^.next := next
    else if @self = gs.threads then { if prev = nil, then this ThreadState is either absent from gs.threads or is its first item. }
      gs.threads := next;
    if Assigned(next) then
      next^.prev := prev;
    prev := nil;
    next := nil;
{$endif SUPPORT_INIT_HEAP_PROCESS_WIDE and HAS_SYSOSFREE}
    vOs := varOS;
    while Assigned(vOs) do
    begin
      vOs^.threadState := nil;
      vOs := vOs^.next;
    end;
  {$ifndef HEAP_INC_X86ISH_MEMORY_MODEL} WriteBarrier; {$endif} { Increment gs.orphanedThreadCounter after zeroing threadStates. }
    inc(gs.orphanedThreadCounter);
    varOS := nil;
    gs.varFree.Consume(varFree);
    if gs.lockUse <> 0 then
      LeaveCriticalSection(gs.lock);

    ReplaceFreeOS1(nil); { Does not require gs.lock. }
    Poison;
  end;

  procedure HeapInc.ThreadState.AdoptArena(arena: pFixedArena);
  var
    sizeIndex: SizeUint;
    nextArena: pFixedArena;
  begin
    sizeIndex := arena^.sizeIndex;
    inc(used, arena^.usedSizeMinus1 + 1); { maxUsed is updated at the end of AdoptVarOwner. }

    { Orphan frees all empty arenas, so adopted arena can’t be empty. }
    if arena^.usedSizeMinus1 < arena^.almostFullThreshold + arena^.chunkSize then
    begin
      { Add arena to partialArenas[sizeIndex]. }
      nextArena := partialArenas[sizeIndex];
      arena^.prev := nil;
      arena^.next := nextArena;
      if Assigned(nextArena) then
        nextArena^.prev := arena;
      partialArenas[sizeIndex] := arena;
    end else
      inc(allocatedByFullArenas[sizeIndex], pVarHeader(arena)[-1].sizeFlags and VarSizeMask);
  end;

  procedure HeapInc.ThreadState.AdoptVarOwner(p: pointer);
  var
    statv, pSize: SizeUint;
    pSizeFlags: uint32;
    vOs, osNext: pVarOSChunk;
  begin
    vOs := p + pVarHeader(p)[-1].ofsToOs;
    vOs^.threadState := @self;

    { Add OS chunk to varOS. }
    vOs^.prev := nil;
    osNext := varOS;
    vOs^.next := osNext;
    if Assigned(osNext) then
      osNext^.prev := vOs;
    varOS := vOs;

  {$ifdef HAS_SYSOSFREE}
    statv := allocated + vOs^.size;
    allocated := statv;
    inc(statv, gs.hugeUsed);
    if statv > maxAllocated then
      maxAllocated := statv;
  {$endif HAS_SYSOSFREE}

    p := pointer(vOs) + (VarOSChunkDataOffset + VarHeaderSize);
    pSize := 0; { To start the loop with inc(p, pSize). }
    repeat
      inc(p, pSize);
      pSize := pVarHeader(p - VarHeaderSize)^.sizeFlags;
      pSizeFlags := pSize;
      pSize := pSize and SizeUint(-VarSizeQuant);
      if pSize = TrailingSentinelChunkSize then
        break;
      if pSizeFlags and UsedFlag <> 0 then
      begin
        inc(used, pSize); { Speculate not an arena. maxUsed is updated after the loop. }
        if pSizeFlags and FixedArenaFlag <> 0 then
        begin
          dec(used, pSize);
          AdoptArena(p);
        end;
      end else
        if uint32(pSize) >= MinSearchableVarChunkSize then
        begin
          gs.varFree.Remove(p);
          varFree.Add(p, pFreeVarChunk(p)^.binIndex);
        end;
    until false;

    statv := used + {$ifdef HAS_SYSOSFREE} gs.hugeUsed {$else} gs.huge.used {$endif};
    if statv > maxUsed then
      maxUsed := statv;
  end;

{$ifndef FPC_SECTION_THREADVARS}
  procedure HeapInc.ThreadState.FixupSelfPtr;
  var
    vOs: pVarOSChunk;
  begin
    vOs := varOS;
    while Assigned(vOs) do
    begin
      vOs^.threadState := @self;
      vOs := vOs^.next;
    end;
  {$if defined(SUPPORT_INIT_HEAP_PROCESS_WIDE) and defined(HAS_SYSOSFREE)}
    { Not sure if required... }
    if Assigned(prev) then
      prev^.next := @self
    else
      gs.threads := @self;
    if Assigned(next) then
      next^.prev := @self;
  {$endif SUPPORT_INIT_HEAP_PROCESS_WIDE and HAS_SYSOSFREE}
  end;
{$endif ndef FPC_SECTION_THREADVARS}
{$endif FPC_HAS_FEATURE_THREADING}

{$ifndef HAS_SYSOSFREE}
  { Simplified AllocVar-style manager specialized for huge chunks. }
  function HeapInc.VarHugeManager.Alloc(size, minSize: SizeUint; countInUsed: boolean): pointer;
  var
    fv: pFreeVarHugeChunk absolute result;
    curFv, altFv, tailFv: pFreeVarHugeChunk;
    curSize, vSize: SizeUint;
    flags: uint32;
  begin
    if size >= SizeUint(-(HeaderSize + Quant - 1)) then { Will overflow. }
      exit(AllocFailed);
    size := (size + (HeaderSize + Quant - 1)) and SizeUint(-Quant);
    minSize := (minSize + (HeaderSize + Quant - 1)) and SizeUint(-Quant);

  {$ifdef FPC_HAS_FEATURE_THREADING}
    { VarHugeManager synchronization is guarded with lockUse <> 0 to allow some allocations without the initialized thread manager.
      See the same guards in ThreadState.Orphan, and also https://gitlab.com/freepascal.org/fpc/source/-/work_items/41782. }
    if gs.lockUse <> 0 then EnterCriticalSection(lock);
  {$endif FPC_HAS_FEATURE_THREADING}
    { Uses linear search unlike AllocVar. Could ideally use a red-black tree but there shouldn’t be too many fragments,
      or at least the performance of this search shouldn’t be that important. }
    fv := nil; { Smallest fit for size. }
    altFv := nil; { Largest fit for minSize. }
    curFv := freelist;
    while Assigned(curFv) do
    begin
      curSize := pVarHugeHeader(curFv)[-1].size;
      if size <= curSize then
      begin
        if not Assigned(fv) or (curSize < pVarHugeHeader(fv)[-1].size) then
        begin
          fv := curFv;
          if size + size div 8 >= curSize then { Stop on good enough fit. }
            break;
        end;
      end else
        if (minSize <= curSize) and (not Assigned(altFv) or (curSize > pVarHugeHeader(altFv)[-1].size)) then
          altFv := curFv;
      curFv := curFv^.next;
    end;
    if not Assigned(fv) and Assigned(altFv) then
    begin
      fv := altFv;
      size := pVarHugeHeader(altFv)[-1].size;
    end;
    if Assigned(fv) then
      RemoveFromFreelist(fv)
    else
    begin
      fv := AllocNew(size);
      if not Assigned(fv) then { AllocNew releases the lock on failure. }
        exit;
    end;

    { Result will be allocated at the beginning of fv; maybe format the remainder and add it back to freelist. }
    vSize := pVarHugeHeader(fv)[-1].size - size;
    flags := pVarHugeHeader(result)[-1].flags;
    { Allow leaving a non-searchable tail if non-last.
      “vSize >= Quant” if non-last, “vSize >= MinSearchable” if last. }
    if vSize >= Quant + (MinSearchable - Quant) div HugeLastFlag * (flags and HugeLastFlag) then
    begin
      pVarHugeHeader(result)[-1].size := size;
      pVarHugeHeader(result)[-1].flags := flags and uint32(not HugeLastFlag) + UsedFlag;
      tailFv := result + size; { fv (result) = allocated block, tailFv = remainder. }
      pVarHugeHeader(tailFv)[-1].size := vSize;
      pVarHugeHeader(tailFv)[-1].flags := flags and HugeLastFlag;
      { Chunk to the right retains its PrevFreeFlag. }
      if flags and HugeLastFlag = 0 then
        pFreeVarHugeTail(pointer(tailFv) + vSize - (HeaderSize + FreeVarHugeTailSize))^.size := vSize;
      if lastChunk = result then
        lastChunk := tailFv;
      AddToFreelist(tailFv);
    end else
    begin
      { Use the entire chunk. }
      inc(vSize, size);
      pVarHugeHeader(result)[-1].flags := flags + UsedFlag;
      if flags and HugeLastFlag = 0 then
        dec(pVarHugeHeader(result + vSize - HeaderSize)^.flags, PrevIsFreeFlag);
      size := vSize;
    end;

    if countInUsed then
      inc(used, size);
  {$ifdef FPC_HAS_FEATURE_THREADING}
    if gs.lockUse <> 0 then LeaveCriticalSection(lock);
  {$endif FPC_HAS_FEATURE_THREADING}
  end;

  function HeapInc.VarHugeManager.Free(p: pointer; countInUsed: boolean): SizeUint;
  var
    fSize, prevSize: SizeUint;
    next, prev, next2: pVarHugeHeader;
    fFlags: uint32;
  begin
  {$ifdef FPC_HAS_FEATURE_THREADING}
    if gs.lockUse <> 0 then EnterCriticalSection(lock);
  {$endif FPC_HAS_FEATURE_THREADING}
    fSize := pVarHugeHeader(p)[-1].size;
    fFlags := pVarHugeHeader(p)[-1].flags;
    result := fSize;
    if countInUsed then
      dec(used, result);

    { If next/prev are free, remove them from varFree and merge with f — (f)uture (f)ree chunk that starts at p and has fSize and fFlags. }
    if fFlags and HugeLastFlag = 0 then
    begin
      next := p + fSize;
      if next[-1].flags and UsedFlag = 0 then
      begin
        if lastChunk = next then
          lastChunk := p;
        inc(fSize, next[-1].size);
        inc(fFlags, next[-1].flags and HugeLastFlag);
        RemoveFromFreelist(next);
        { Chunk to the right retains its PrevFreeFlag. }
      end;
    end;

    if fFlags and PrevIsFreeFlag <> 0 then
    begin
      prevSize := pFreeVarHugeTail(p - (HeaderSize + FreeVarHugeTailSize))^.size;
      prev := p - prevSize;
      if lastChunk = p then
        lastChunk := prev;
      p := prev;
      inc(fSize, prevSize);
      dec(fFlags, PrevIsFreeFlag); { prev flags must be 0. }
      RemoveFromFreelist(p);
    end;

    pVarHugeHeader(p)[-1].size := fSize;
    pVarHugeHeader(p)[-1].flags := fFlags - UsedFlag;
    if fFlags and HugeLastFlag = 0 then
    begin
      next2 := p + fSize;
      next2[-1].flags := next2[-1].flags or PrevIsFreeFlag; { Could have it already. }
      pFreeVarHugeTail(pointer(next2) - (HeaderSize + FreeVarHugeTailSize))^.size := fSize;
    end;
    AddToFreelist(p);
  {$ifdef FPC_HAS_FEATURE_THREADING}
    if gs.lockUse <> 0 then LeaveCriticalSection(lock);
  {$endif FPC_HAS_FEATURE_THREADING}
    dec(result, HeaderSize);
  end;

  function HeapInc.VarHugeManager.TryResize(p: pointer; size: SizeUint): pointer;
  begin
    if size >= SizeUint(-(HeaderSize + Quant - 1)) then { Will overflow. }
      exit(AllocFailed);
    size := (size + (HeaderSize + Quant - 1)) and SizeUint(-Quant);
    if size = pVarHugeHeader(p)[-1].size then { Unlike TryResizeVar that can reallocate aggressively, this is going to be a no-op, so check early and exit without blocking. }
      exit(p);

  {$ifdef FPC_HAS_FEATURE_THREADING}
    if gs.lockUse <> 0 then EnterCriticalSection(lock);
  {$endif FPC_HAS_FEATURE_THREADING}
    result := TryResizeAndUnlock(p, size);
  end;

  function HeapInc.VarHugeManager.TryResizeAndUnlock(p: pointer; size: SizeUint): pointer;
  var
    ar: pointer absolute result;
    fp: pointer;
    next: pVarHugeHeader;
    arSize, prevSize, oldpsize, fSize: SizeUint;
    arFlags, oldpflags: uint32;
    matchesLast, sbrkProcd: boolean;
  begin
    { ar + arSizeFlags (from “around”) is the chunk made from p and its adjacent free chunks. }
    ar := p;
    arSize := pVarHugeHeader(ar - HeaderSize)^.size;
    arFlags := pVarHugeHeader(ar - HeaderSize)^.flags;
    oldpsize := arSize; { Just like in AllocVar, moving can overwrite the p header. }
    oldpflags := arFlags;
    matchesLast := lastChunk = p;

    if arFlags and HugeLastFlag = 0 then
    begin
      next := ar + arSize;
      if next[-1].flags and UsedFlag = 0 then
      begin
        matchesLast := lastChunk = next;
        inc(arSize, next[-1].size);
        inc(arFlags, next[-1].flags and HugeLastFlag);
      end;
    end;

    if size > arSize then { Does not fit without moving? Unlike TryResizeVar, p is not moved aggresively. }
    begin
      if arFlags and PrevIsFreeFlag <> 0 then
      begin
        prevSize := pFreeVarHugeTail(ar - (HeaderSize + FreeVarHugeTailSize))^.size;
        dec(ar, prevSize);
        inc(arSize, prevSize);
        dec(arFlags, PrevIsFreeFlag);
      end;

      if size > arSize then { “ar” has no way to fit the new chunk. }
      begin
        result := nil;
        { Try our luck with extending ar? }
        if matchesLast and lastAllocWasSbrkish then
        begin
          if not Assigned(AllocMore(size - arSize, @sbrkProcd)) then
            exit; { AllocMore releases the lock on failure. }
          if sbrkProcd then
            exit(TryResizeAndUnlock(p, size)); { For simplicity, just retry. }
        end;
      {$ifdef FPC_HAS_FEATURE_THREADING}
        if gs.lockUse <> 0 then LeaveCriticalSection(lock);
      {$endif FPC_HAS_FEATURE_THREADING}
        exit;
      end;

      RemoveFromFreelist(ar);
      Move(p^, ar^, oldpsize - HeaderSize); { Unlike TryResizeVar, this happens only when growing, so the amount to move is always oldpsize. }
    end;

    if (oldpflags and HugeLastFlag = 0) and (pVarHugeHeader(p + oldpsize)[-1].flags and UsedFlag = 0) then
      RemoveFromFreelist(p + oldpsize);
    dec(used, oldpsize);

    { Format the free chunk after ar, or its absence. }
    fSize := arSize - size;
    if fSize >= Quant + (MinSearchable - Quant) div HugeLastFlag * (arFlags and HugeLastFlag) then
    begin
      arSize := size;
      fp := ar + size;
      pVarHugeHeader(fp)[-1].size := fSize;
      pVarHugeHeader(fp)[-1].flags := arFlags and HugeLastFlag;
      if matchesLast then
        lastChunk := fp;
      if arFlags and HugeLastFlag = 0 then
      begin
        pFreeVarHugeTail(fp + fSize - (HeaderSize + FreeVarHugeTailSize))^.size := fSize;
        pVarHugeHeader(fp + fSize)[-1].flags := pVarHugeHeader(fp + fSize)[-1].flags or PrevIsFreeFlag; { May have had it already. }
      end;
      arFlags := arFlags and uint32(not HugeLastFlag);
      AddToFreelist(fp);
    end else
    begin
      if matchesLast then
        lastChunk := ar;
      if arFlags and HugeLastFlag = 0 then
        pVarHugeHeader(ar + arSize)[-1].flags := pVarHugeHeader(ar + arSize)[-1].flags and uint16(not PrevIsFreeFlag) { May not have had it already. }
    end;

    pVarHugeHeader(ar)[-1].size := arSize;
    pVarHugeHeader(ar)[-1].flags := arFlags;

    inc(used, arSize);
  {$ifdef FPC_HAS_FEATURE_THREADING}
    if gs.lockUse <> 0 then LeaveCriticalSection(lock);
  {$endif FPC_HAS_FEATURE_THREADING}
  end;

  { Assigned(sbrkProcd) is also expectResultInFreelist. }
  function HeapInc.VarHugeManager.AllocMore(size: SizeUint; sbrkProcd: pBoolean = nil): pFreeVarHugeChunk;
  var
    lastCh: pointer;
  begin
    result := nil;
    if size < SizeUint(-(SysOSAllocQuant - 1)) then { Won’t overflow. }
    begin
      size := (size + (SysOSAllocQuant - 1)) and SizeUint(-SysOSAllocQuant);
      result := SysOSAlloc(size);
    end;
    if not Assigned(result) then
    begin
    {$ifdef FPC_HAS_FEATURE_THREADING}
      if gs.lockUse <> 0 then LeaveCriticalSection(lock);
    {$endif FPC_HAS_FEATURE_THREADING}
      exit(AllocFailed);
    end;
    inc(pointer(result), HeaderSize);
    inc(allocated, size);

    { Format as a separate chunk. }
    pVarHugeHeader(result)[-1].size := size;
    pVarHugeHeader(result)[-1].flags := HugeLastFlag;

    lastCh := lastChunk;
    lastAllocWasSbrkish := not Assigned(lastCh) or (result = lastCh + pVarHugeHeader(lastCh)[-1].size); { If the first chunk ever, count as if sbrk succeed. }
    if Assigned(sbrkProcd) then
      sbrkProcd^ := lastAllocWasSbrkish;
    if lastAllocWasSbrkish and Assigned(lastCh) then
      { Append to the last chunk. }
      if pVarHugeHeader(lastCh)[-1].flags and UsedFlag = 0 then
      begin
        { Last chunk is free: merge. }
        inc(pVarHugeHeader(lastCh)[-1].size, size);
        result := lastCh;
        if not Assigned(sbrkProcd) then { = not expectResultInFreelist }
          RemoveFromFreelist(lastCh);
        exit;
      end else
        { Last chunk is used: remove its HugeLastFlag. }
        dec(pVarHugeHeader(lastCh)[-1].flags, HugeLastFlag)
    else
    begin
      { Indeed a separate chunk. }
    {$ifdef DEBUG_HEAP_INC}
      inc(nRanges, ord(nRanges < length(ranges)));
      ranges[nRanges - 1] := result;
    {$endif DEBUG_HEAP_INC}
    end;
    lastChunk := result;
    if Assigned(sbrkProcd) then { = expectResultInFreelist }
      AddToFreelist(result);
  end;

  function HeapInc.VarHugeManager.AllocNew(size: SizeUint): pFreeVarHugeChunk; { Used by Alloc, result is expected to not be in freelist. }
  var
    allocSize: SizeUint;
    lastCh: pointer;
  begin
    allocSize := size;
    { If SysOSAlloc worked like sbrk last time, that is, returned exactly the end of the previous SysOSAlloc, expect it will do so again,
      so if the last chunk is free, allocate only the difference. }
    lastCh := lastChunk;
    if lastAllocWasSbrkish and (pVarHugeHeader(lastCh)[-1].flags and UsedFlag = 0) then
    begin
      dec(SizeInt(allocSize), SizeInt(pVarHugeHeader(lastCh)[-1].size));
      { I would like to say that this is impossible, but it is possible with maliciously low GrowHeapSize2, and overall it would be unsettling to skip this check. }
      if SizeInt(allocSize) <= 0 then
      begin
        RemoveFromFreelist(lastCh);
        exit(lastCh);
      end;
    end;
    result := AllocMore(allocSize);
    if not Assigned(result) or (pVarHugeHeader(result)[-1].size >= size) then
      exit;
    { Retry if allocated less than requested due to wrong sbrk expectations. Second attempt will not have these expectations anymore. }
    AddToFreelist(result);
    result := AllocNew(size);
  end;

  procedure HeapInc.VarHugeManager.AddToFreelist(fv: pointer);
  var
    next: pFreeVarHugeChunk;
  begin
    if pVarHugeHeader(fv)[-1].size < MinSearchable then
      exit;
    next := freelist;
    pFreeVarHugeChunk(fv)^.prev := nil;
    pFreeVarHugeChunk(fv)^.next := next;
    freelist := fv;
    if Assigned(next) then
      next^.prev := fv;
  end;

  procedure HeapInc.VarHugeManager.RemoveFromFreelist(fv: pointer);
  var
    prev, next: pFreeVarHugeChunk;
  begin
    if pVarHugeHeader(fv)[-1].size < MinSearchable then
      exit;
    prev := pFreeVarHugeChunk(fv)^.prev;
    next := pFreeVarHugeChunk(fv)^.next;
    if Assigned(prev) then
      prev^.next := next
    else
      freelist := next;
    if Assigned(next) then
      next^.prev := prev;
  end;
{$endif not HAS_SYSOSFREE}

  class function HeapInc.AllocFailed: pointer;
  begin
    if not ReturnNilIfGrowHeapFails and not thisTs.failQuietly then
      HandleError(203);
    result := nil;
  end;

function SysGetFPCHeapStatus:TFPCHeapStatus;
var
  ts: HeapInc.pThreadState;
  hugeUsed: SizeUint;
begin
  ts := @HeapInc.thisTs;
  hugeUsed := {$ifdef HAS_SYSOSFREE} HeapInc.gs.hugeUsed {$else} HeapInc.gs.huge.used {$endif};
  ts^.UpdateMaxStats(hugeUsed); { Cheat to avoid clearly implausible values like current > max. }
  result.MaxHeapSize := {$ifdef HAS_SYSOSFREE} ts^.maxAllocated {$else} HeapInc.gs.huge.allocated {$endif};
  result.MaxHeapUsed := ts^.maxUsed;
  result.CurrHeapSize := {$ifdef HAS_SYSOSFREE} hugeUsed + ts^.allocated {$else} HeapInc.gs.huge.allocated {$endif};
{$ifndef HAS_SYSOSFREE}
  if result.CurrHeapSize > result.MaxHeapSize then { Possible because of not locking gs.huge. }
    result.MaxHeapSize := result.CurrHeapSize;
{$endif not HAS_SYSOSFREE}
  result.CurrHeapUsed := hugeUsed + ts^.used;
  result.CurrHeapFree := result.CurrHeapSize - result.CurrHeapUsed;
end;

function SysGetHeapStatus :THeapStatus;
var
  fhs: TFPCHeapStatus;
begin
  fhs := SysGetFPCHeapStatus;
  FillChar((@result)^, sizeof(result), 0);
  result.TotalAllocated   := fhs.CurrHeapUsed;
  result.TotalFree        := fhs.CurrHeapSize - fhs.CurrHeapUsed;
  result.TotalAddrSpace   := fhs.CurrHeapSize;
end;

function SysGetMem(size : ptruint):pointer;
var
  ts: HeapInc.pThreadState;
begin
  ts := @HeapInc.thisTs;
  if size <= HeapInc.MaxFixedChunkSize - HeapInc.CommonHeaderSize then
  begin
    size := HeapInc.SizeMinus1ToIndex(size + (HeapInc.CommonHeaderSize - 1)); { Convert to sizeIndex. }
    exit(ts^.AllocFixed(size));
  end;
{$ifdef FPC_HAS_FEATURE_THREADING}
  if Assigned(ts^.incomingToFree) then
    ts^.FlushIncomingToFree;
{$endif}
  if (size < GrowHeapSize2 div 2) { Approximate idea on the max size of the variable chunk. Approximate because size does not include headers but GrowHeapSize2 does. }
    and (size <= HeapInc.MaxVarChunkSize - HeapInc.VarHeaderSize) then
    result := ts^.AllocVar(size, 0)
  else
    result := ts^.AllocHuge(size);
end;

function SysTryGetMem(size : ptruint):pointer;
var
  ts: HeapInc.pThreadState;
  wasQuiet: boolean;
begin
  ts := @HeapInc.thisTs;
  { a heap used after FinalizeHeap reports that as before }
  if ts^.poisoned then
    exit(SysGetMem(size));
  wasQuiet := ts^.failQuietly;
  ts^.failQuietly := true;
  result := SysGetMem(size);
  ts^.failQuietly := wasQuiet;
end;

function SysFreeMem(p: pointer): ptruint;
var
  ts: HeapInc.pThreadState;
  h: SizeInt;
begin
  if Assigned(p) then
    begin
      ts := @HeapInc.thisTs;
      h := int16(HeapInc.pCommonHeader(p - HeapInc.CommonHeaderSize)^.h);
      if HeapInc.IsFixedHeader(uint16(h)) then
        result := ts^.FreeFixed(p, h {$ifdef FPC_HAS_FEATURE_THREADING}, true {$endif})
      else
      begin
      {$ifdef FPC_HAS_FEATURE_THREADING}
        if Assigned(ts^.incomingToFree) then
          ts^.FlushIncomingToFree;
      {$endif}
        if HeapInc.pVarHeader(p)[-1].sizeFlags >= HeapInc.VarSizeQuant then
          result := ts^.FreeVar(p)
        else
          result := ts^.FreeHuge(p);
      end;
    end
  else
    result := 0;
end;

function SysMemSize(p: pointer): ptruint;
begin
  result := PtrUint(p);
  if not Assigned(p) then
    exit;
  PtrInt(result) := int16(HeapInc.pCommonHeader(p - HeapInc.CommonHeaderSize)^.h);
  if HeapInc.IsFixedHeader(uint16(result)) then
    exit(HeapInc.pFixedArena(p - (HeapInc.FixedArenaDataOffset + HeapInc.CommonHeaderSize - 2 * HeapInc.FixedChunkOffsetDivisor) + PtrInt(result) * HeapInc.FixedChunkOffsetDivisor)^.chunkSize - HeapInc.CommonHeaderSize);
  result := HeapInc.pVarHeader(p - HeapInc.VarHeaderSize)^.sizeFlags;
  if uint32(result) >= HeapInc.VarSizeQuant then
    exit(uint32(result) and HeapInc.VarSizeMask - HeapInc.VarHeaderSize);
{$ifdef HAS_SYSOSFREE}
  result := HeapInc.pHugeChunk(p - HeapInc.HugeChunkDataOffset)^.size - HeapInc.HugeChunkDataOffset;
{$else HAS_SYSOSFREE}
  result := HeapInc.pVarHugeHeader(p)[-1].size - HeapInc.VarHugeManager.HeaderSize;
{$endif HAS_SYSOSFREE}
end;

function SysReAllocMem(var p: pointer; size: ptruint):pointer;
var
  ts: HeapInc.pThreadState;
  h: SizeInt;
  oldOrCopySize: SizeUint;
  newp: pointer;
begin
  result := p; { Use as old p value until freed etc. }
  if (size = 0) or not Assigned(result) then { Special cases; check at once. }
  begin
    if size = 0 then
    begin
      SysFreeMem(result);
      result := nil;
    end else
      result := SysGetMem(size);
    p := result;
    exit;
  end;
  h := int16(HeapInc.pCommonHeader(result - HeapInc.CommonHeaderSize)^.h);
  if HeapInc.IsFixedHeader(uint16(h)) then
  begin
    if (size <= HeapInc.MaxFixedChunkSize - HeapInc.CommonHeaderSize)
      and (HeapInc.pFixedArena(result - (HeapInc.FixedArenaDataOffset + HeapInc.CommonHeaderSize - 2 * HeapInc.FixedChunkOffsetDivisor) + h * HeapInc.FixedChunkOffsetDivisor)^.sizeIndex
           = uint16(HeapInc.SizeMinus1ToIndex(size + (HeapInc.CommonHeaderSize - 1)))) then
      exit;
  end else
  begin
    ts := @HeapInc.thisTs;
  {$ifdef FPC_HAS_FEATURE_THREADING}
    if Assigned(ts^.incomingToFree) then
      ts^.FlushIncomingToFree;
  {$endif FPC_HAS_FEATURE_THREADING}
    if HeapInc.pVarHeader(result)[-1].sizeFlags >= HeapInc.VarSizeQuant then
      newp := ts^.TryResizeVar(result, size)
    else
      newp := ts^.TryResizeHuge(result, size);
    if Assigned(newp) then
    begin
      p := newp;
      exit(newp);
    end;
  end;

  { Generic fallback: GetMem + Move + FreeMem. }
  oldOrCopySize := SysMemSize(result);
  newp := SysGetMem(size);
  if not Assigned(newp) then
  begin
    { Don’t fail if shrinking. If growing failed, return nil, but keep the old p. }
    if size > oldOrCopySize then
      result := nil;
    exit;
  end;
  p := newp;
  if oldOrCopySize > size then
    oldOrCopySize := size;
  Move(result^, newp^, oldOrCopySize);
  SysFreeMem(result);
  result := newp;
end;

Function SysFreeMemSize(p: pointer; size: ptruint):ptruint;
begin
  { can't free partial blocks, ignore size }
  result := SysFreeMem(p);
end;

function SysAllocMem(size: ptruint): pointer;
begin
  result := SysGetMem(size);
  if Assigned(result)
{$if defined(HAS_SYSOSFREE) and declared(SysOSAllocZeroesIfAtLeast)}
    and not
    (
      not HeapInc.IsFixedHeader(HeapInc.pCommonHeader(result)[-1].h) and
      (HeapInc.pVarHeader(result)[-1].sizeFlags < HeapInc.VarSizeQuant) { Huge chunk allocated, so it must have used a separate SysOSAlloc. }
    {$if SysOSAllocZeroesIfAtLeast > 0}
      and (HeapInc.pHugeChunk(result - HeapInc.HugeChunkDataOffset)^.size >= SysOSAllocZeroesIfAtLeast) { SysOSAlloc that large claims to return zeroed memory. }
    {$endif}
    )
{$endif HAS_SYSOSFREE and SysOSAllocZeroesIfAtLeast}
  then
    FillChar(result^, SysMemSize(result), 0);
end;

{*****************************************************************************
                                 InitHeap
*****************************************************************************}

{$ifdef FPC_HAS_FEATURE_THREADING}
{$ifdef SUPPORT_INIT_HEAP_PROCESS_WIDE}
{ DeferInitHeapProcessWide / DoneHeapProcessWide are meant to support DLL_PROCESS_ATTACH / DLL_PROCESS_DETACH.
  Otherwise InitHeapThread + FinalizeHeap called per thread do their best with refcounting... }
procedure DeferInitHeapProcessWide;
begin
  HeapInc.gs.askedForProcessWideLockInitialization := true; { Called before InitSystemThreads, cannot initialize the lock... }
end;

procedure DoneHeapProcessWide;
begin
  if HeapInc.gs.lockUse <> HeapInc.gs.LockInitializedProcessWide then
    exit;
{$ifdef HAS_SYSOSFREE}
  { Just Orphan all threads.
    Careful: for Orphan to work from another thread (one that called DoneHeapProcessWide),
    flushes shouldn’t call SysFreeMem because SysFreeMem works with thisTs instead of @self.
    (See the comment in FreeToFreeList.)

    This entire thing is just to handle the case of unloading a DLL before terminating the thread that used this DLL
    (https://gitlab.com/freepascal.org/fpc/source/-/merge_requests/1173). }

  while Assigned(HeapInc.gs.threads) do
    HeapInc.gs.threads^.Orphan;
{$endif HAS_SYSOSFREE}
  HeapInc.gs.lockUse := 0;
{$ifndef HAS_SYSOSFREE}
  DoneCriticalSection(HeapInc.gs.huge.lock);
{$endif not HAS_SYSOSFREE}
  DoneCriticalSection(HeapInc.gs.lock);
end;
{$endif SUPPORT_INIT_HEAP_PROCESS_WIDE}

{ This function will initialize the Heap manager and need to be called from
  the initialization of the system unit }
procedure InitHeapThread;
{$if defined(SUPPORT_INIT_HEAP_PROCESS_WIDE) and defined(HAS_SYSOSFREE)}
var
  ts, next: HeapInc.pThreadState;
{$endif SUPPORT_INIT_HEAP_PROCESS_WIDE and HAS_SYSOSFREE}
begin
{$ifdef SUPPORT_INIT_HEAP_PROCESS_WIDE}
  if (HeapInc.gs.lockUse = 0) and HeapInc.gs.askedForProcessWideLockInitialization then
  begin
    HeapInc.gs.lockUse := HeapInc.gs.LockInitializedProcessWide;
    InitCriticalSection(HeapInc.gs.lock);
  {$ifndef HAS_SYSOSFREE}
    InitCriticalSection(HeapInc.gs.huge.lock);
  {$endif not HAS_SYSOSFREE}
  end else
{$endif SUPPORT_INIT_HEAP_PROCESS_WIDE}
  if (HeapInc.gs.lockUse >= 0) and ({$ifdef VER3_2} InterlockedIncrement {$else} AtomicIncrement {$endif} (HeapInc.gs.lockUse) = 1) then
  begin
    InitCriticalSection(HeapInc.gs.lock);
  {$ifndef HAS_SYSOSFREE}
    InitCriticalSection(HeapInc.gs.huge.lock);
  {$endif not HAS_SYSOSFREE}
  end;

{$if defined(SUPPORT_INIT_HEAP_PROCESS_WIDE) and defined(HAS_SYSOSFREE)}
  { Add to gs.threads. }
  ts := @HeapInc.thisTs;
  EnterCriticalSection(HeapInc.gs.lock);
  next := HeapInc.gs.threads;
  { Check if already in gs.threads; this function can in principle be called twice on the same thread (or at least I did call redundant InitThread for some time...). }
  if not Assigned(ts^.prev) and (ts <> next) then
  begin
    ts^.next := next;
    if Assigned(next) then
      next^.prev := ts;
    HeapInc.gs.threads := ts;
  end;
  LeaveCriticalSection(HeapInc.gs.lock);
{$endif SUPPORT_INIT_HEAP_PROCESS_WIDE and HAS_SYSOSFREE}
end;
{$endif FPC_HAS_FEATURE_THREADING}

procedure InitHeap; public name '_FPC_InitHeap';
begin
  { we cannot initialize the locks here yet, thread support is
    not loaded yet }
end;

procedure RelocateHeap;
begin
{$ifdef FPC_HAS_FEATURE_THREADING}
  if HeapInc.gs.lockUse <> 0 then
    exit;
  InitHeapThread; { Initializes the lock and sets lockUse = 1 (or maybe LockInitializedProcessWide). }
{$ifndef FPC_SECTION_THREADVARS}
  { threadState pointers still point to main thread's thisTs, but they
    have a reference to the global main thisTs, fix them to point
    to the main thread specific variable.
    even if section threadvars are used, this shouldn't cause problems as threadState pointers simply
    do not change but we do not need it }
  HeapInc.thisTs.FixupSelfPtr;
{$endif FPC_SECTION_THREADVARS}
  if MemoryManager.RelocateHeap <> nil then
    MemoryManager.RelocateHeap();
{$endif FPC_HAS_FEATURE_THREADING}
end;

procedure FinalizeHeap;
begin
  { Do not try to do anything if the heap manager already reported an error }
  if (errorcode=203) or (errorcode=204) then
    exit;
{$ifdef FPC_HAS_FEATURE_THREADING}
  HeapInc.thisTs.Orphan;
  if (HeapInc.gs.lockUse > 0) and ({$ifdef VER3_2} InterlockedDecrement {$else} AtomicDecrement {$endif} (HeapInc.gs.lockUse) = 0) then
  begin
  {$ifndef HAS_SYSOSFREE}
    DoneCriticalSection(HeapInc.gs.huge.lock);
  {$endif not HAS_SYSOSFREE}
    DoneCriticalSection(HeapInc.gs.lock);
  end;
{$else FPC_HAS_FEATURE_THREADING}
  HeapInc.thisTs.FreeEmptyArenas;
  HeapInc.thisTs.ReplaceFreeOS1(nil);
  HeapInc.thisTs.Poison;
{$endif FPC_HAS_FEATURE_THREADING}
end;

{$endif ndef HAS_MEMORYMANAGER}

procedure HeapMinimize; { Here because is not present as a field of MemoryManager and depends on HeapInc. }
{$ifndef HAS_MEMORYMANAGER}
var
  ts: HeapInc.pThreadState;
begin
  ts := @HeapInc.thisTs;
{$ifdef FPC_HAS_FEATURE_THREADING}
  if Assigned(ts^.outgoingToFree) then
    ts^.FlushOutgoingToFree;
  if Assigned(ts^.incomingToFree) then
    ts^.FlushIncomingToFree;
{$endif FPC_HAS_FEATURE_THREADING}
  ts^.FreeEmptyArenas;
  ts^.ReplaceFreeOS1(nil);
end;
{$else HAS_MEMORYMANAGER}
begin
end;
{$endif HAS_MEMORYMANAGER}

{$endif FPC_HAS_FEATURE_HEAP}
