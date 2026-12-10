{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ An interface field of a record carrying System.WeakAttribute is not
  reference counted and reads nil once the object it names is destroyed: in a
  local, a copy, a value parameter, a function result, a record nested in
  another or in a class, and an element of a dynamic array that is grown,
  shrunk, inserted into, deleted from, concatenated or copied. A memory
  manager that never reuses a block and fills it when it is freed shows that
  the destruction of the object writes nothing into memory given back before;
  a frame probe looks for the same on the stack (a probe: it sees a write
  only where the frame it fills overlaps the storage that went). A record's
  Finalize operator that stores a weak reference into an element that stays,
  while the array shrinks, is seen too. }
program tweak10;

{$mode delphi}
{$modeswitch prefixedattributes}
{$modeswitch arrayoperators}

type
  IPing = interface
    ['{3B7D2C10-5E4A-4F61-9C8B-1A2D3E4F5B6C}']
    function Ping: LongInt;
    function Refs: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    destructor Destroy; override;
    function Ping: LongInt;
    function Refs: LongInt;
  end;

  TRec = record
    [Weak] Faint: IPing;
    Name: AnsiString;
  end;
  TRecArr = array of TRec;

  TNest = record
    Inner: TRec;
    Pair: array[0..1] of TRec;
  end;

  THolder = class
    Rec: TRec;
  end;

  { its Finalize stores a weak reference into the first element of gReentArr }
  TReent = record
    [Weak] Faint: IPing;
    Tag: LongInt;
    class operator Finalize(var aRec: TReent);
  end;
  TReentArr = array of TReent;

  TProbeFrame = array[0..255] of Pointer;

{ the memory manager: a freed block is filled and kept }
const
  cMagic = PtrUInt($5EED1234);
  cFill = $A5;
  cKeepMax = 20000;

type
  PHead = ^THead;
  THead = record
    Magic: PtrUInt;
    Size: PtrUInt;
  end;

var
  gOldManager: TMemoryManager;
  gKept: array[0..cKeepMax - 1] of PHead;
  gKeptCount: LongInt;
  gDestroyed: LongInt;

{ the blocks this manager handed out, so that a block it did not allocate is
  never read before its start: open addressing, a deleted slot marked }
const
  cOwnedSize = 1 shl 17;
  cDeleted = Pointer(1);
var
  gOwned: array[0..cOwnedSize - 1] of Pointer;
  gOwnedUsed: LongInt;

function OwnedSlot(p: Pointer): LongInt;
var
  lIdx: LongInt;
begin
  lIdx := LongInt((PtrUInt(p) shr 4) and (cOwnedSize - 1));
  while gOwned[lIdx] <> nil do
  begin
    if gOwned[lIdx] = p then
      Exit(lIdx);
    lIdx := (lIdx + 1) and (cOwnedSize - 1);
  end;
  Result := -1;
end;

procedure OwnedAdd(p: Pointer);
var
  lIdx: LongInt;
begin
  if gOwnedUsed >= cOwnedSize div 2 then
  begin
    Writeln('the test''s memory manager is full');
    Halt(250);
  end;
  lIdx := LongInt((PtrUInt(p) shr 4) and (cOwnedSize - 1));
  while (gOwned[lIdx] <> nil) and (gOwned[lIdx] <> cDeleted) do
    lIdx := (lIdx + 1) and (cOwnedSize - 1);
  if gOwned[lIdx] = nil then
    Inc(gOwnedUsed);
  gOwned[lIdx] := p;
end;

function HeadOf(p: Pointer): PHead; inline;
begin
  Result := PHead(PtrUInt(p) - SizeOf(THead));
end;

function KeepGetMem(aSize: PtrUInt): Pointer;
var
  lHead: PHead;
begin
  lHead := gOldManager.GetMem(aSize + SizeOf(THead));
  if lHead = nil then
    Exit(nil);
  lHead^.Magic := cMagic;
  lHead^.Size := aSize;
  Result := Pointer(PtrUInt(lHead) + SizeOf(THead));
  OwnedAdd(Result);
end;

function KeepFreeMem(p: Pointer): PtrUInt;
var
  lHead: PHead;
  lSlot: LongInt;
begin
  if p = nil then
    Exit(0);
  lSlot := OwnedSlot(p);
  if lSlot < 0 then
    Exit(gOldManager.FreeMem(p));
  gOwned[lSlot] := cDeleted;
  lHead := HeadOf(p);
  Result := lHead^.Size;
  lHead^.Magic := 0;
  FillChar(p^, lHead^.Size, cFill);
  if gKeptCount < cKeepMax then
  begin
    gKept[gKeptCount] := lHead;
    Inc(gKeptCount);
  end
  else
    gOldManager.FreeMem(lHead);
end;

function KeepFreeMemSize(p: Pointer; aSize: PtrUInt): PtrUInt;
begin
  Result := KeepFreeMem(p);
end;

function KeepAllocMem(aSize: PtrUInt): Pointer;
begin
  Result := KeepGetMem(aSize);
  if Result <> nil then
    FillChar(Result^, aSize, 0);
end;

function KeepMemSize(p: Pointer): PtrUInt;
begin
  if p = nil then
    Result := 0
  else if OwnedSlot(p) >= 0 then
    Result := HeadOf(p)^.Size
  else
    Result := gOldManager.MemSize(p);
end;

{ every block that changes size moves, also one allocated before this
  manager was installed }
function KeepReallocMem(var p: Pointer; aSize: PtrUInt): Pointer;
var
  lNew: Pointer;
  lCount: PtrUInt;
begin
  if p = nil then
    p := KeepGetMem(aSize)
  else if aSize = 0 then
  begin
    KeepFreeMem(p);
    p := nil;
  end
  else
  begin
    lNew := KeepGetMem(aSize);
    lCount := KeepMemSize(p);
    if lCount > aSize then
      lCount := aSize;
    Move(p^, lNew^, lCount);
    KeepFreeMem(p);
    p := lNew;
  end;
  Result := p;
end;

procedure InstallKeepingManager;
var
  lManager: TMemoryManager;
begin
  GetMemoryManager(gOldManager);
  lManager := gOldManager;
  lManager.GetMem := KeepGetMem;
  lManager.FreeMem := KeepFreeMem;
  lManager.FreeMemSize := KeepFreeMemSize;
  lManager.AllocMem := KeepAllocMem;
  lManager.ReAllocMem := KeepReallocMem;
  lManager.MemSize := KeepMemSize;
  SetMemoryManager(lManager);
end;

function FreedUntouched: Boolean;
var
  lIdx: LongInt;
  lByte: PByte;
  lLeft: PtrUInt;
begin
  Result := True;
  for lIdx := 0 to gKeptCount - 1 do
  begin
    lByte := PByte(PtrUInt(gKept[lIdx]) + SizeOf(THead));
    lLeft := gKept[lIdx]^.Size;
    while lLeft > 0 do
    begin
      if lByte^ <> cFill then
        Exit(False);
      Inc(lByte);
      Dec(lLeft);
    end;
  end;
end;

{ the program }

var
  gReentArr: TReentArr;
  gReentRef: IPing;

class operator TReent.Finalize(var aRec: TReent);
begin
  if aRec.Tag = 99 then
  begin
    aRec.Tag := 0;
    gReentArr[0].Faint := gReentRef;
  end;
end;

destructor TObj.Destroy;
begin
  Inc(gDestroyed);
  inherited Destroy;
end;

function TObj.Ping: LongInt;
begin
  Result := 1;
end;

function TObj.Refs: LongInt;
begin
  Result := RefCount;
end;

procedure Check(aOk: Boolean; aCode: LongInt; const aWhat: string);
begin
  if not aOk then
  begin
    Writeln('failed ', aCode, ': ', aWhat);
    Halt(aCode);
  end;
end;

function Count(const aRef: IPing): LongInt;
begin
  Result := aRef.Refs;
end;

function FrameUntouched(var aStrong: IPing): Boolean;
var
  lFrame: TProbeFrame;
  lIdx: LongInt;
begin
  for lIdx := Low(lFrame) to High(lFrame) do
    lFrame[lIdx] := Pointer(PtrUInt($5A5A5A5A));
  aStrong := nil;
  Result := True;
  for lIdx := Low(lFrame) to High(lFrame) do
    if lFrame[lIdx] <> Pointer(PtrUInt($5A5A5A5A)) then
      Result := False;
end;

procedure Dirty;
var
  lFrame: TProbeFrame;
  lIdx: LongInt;
begin
  for lIdx := Low(lFrame) to High(lFrame) do
    lFrame[lIdx] := Pointer(PtrUInt($5A5A5A5A));
end;

function FreshIsNil: Boolean;
var
  lRec: TRec;
begin
  Result := lRec.Faint = nil;
end;

function AllNil(const aArr: TRecArr): Boolean;
var
  lIdx: LongInt;
begin
  Result := True;
  for lIdx := 0 to High(aArr) do
    if aArr[lIdx].Faint <> nil then
      Result := False;
end;

procedure FillWeak(var aArr: TRecArr; const aRef: IPing);
var
  lIdx: LongInt;
begin
  for lIdx := 0 to High(aArr) do
    aArr[lIdx].Faint := aRef;
end;

{ the object goes; every weak reference to it must read nil and nothing
  freed may change }
procedure Goes(var aStrong: IPing; const aArr: TRecArr; aCode: LongInt; const aWhat: string);
var
  lDestroyed: LongInt;
begin
  Check(Count(aStrong) = 1, aCode, aWhat + ': not counted');
  lDestroyed := gDestroyed;
  aStrong := nil;
  Check(gDestroyed = lDestroyed + 1, aCode + 1, aWhat + ': the object goes');
  Check(AllNil(aArr), aCode + 2, aWhat + ': the elements read nil');
  Check(FreedUntouched, aCode + 3, aWhat + ': nothing written into freed memory');
end;

procedure LocalRecord;
var
  lRec: TRec;
  lStrong: IPing;
begin
  lStrong := TObj.Create;
  lRec.Faint := lStrong;
  lRec.Name := 'local';
  Check(Count(lStrong) = 1, 10, 'a weak record field does not count');
  Check(lRec.Faint.Ping = 1, 11, 'a call through it');
  lStrong := nil;
  Check(lRec.Faint = nil, 12, 'it reads nil');
end;

procedure Copies;
var
  lOne, lTwo: TRec;
  lStrong: IPing;
begin
  lStrong := TObj.Create;
  lOne.Faint := lStrong;
  lTwo := lOne;
  Check(Count(lStrong) = 1, 20, 'a copy does not count');
  Check(lTwo.Faint <> nil, 21, 'the copy names the object');
  lStrong := nil;
  Check((lOne.Faint = nil) and (lTwo.Faint = nil), 22, 'both read nil');
end;

function CopyReadsNil(aRec: TRec; var aStrong: IPing): Boolean;
begin
  Result := aRec.Faint <> nil;
  aStrong := nil;
  Result := Result and (aRec.Faint = nil);
end;

procedure CopyLeft(aRec: TRec);
begin
  aRec.Name := 'left';
end;

function MakeRec(const aRef: IPing): TRec;
begin
  Result.Faint := aRef;
  Result.Name := 'made';
end;

var
  gRec: TRec;
  gArr, gOther, gThird: TRecArr;
  gNest, gNestCopy: TNest;
  gHolder: THolder;
  gStrong: IPing;
  gLoop: LongInt;
begin
  InstallKeepingManager;

  Dirty;
  Check(FreshIsNil, 5, 'a local record starts with its weak field nil');

  LocalRecord;
  Copies;

  { a value parameter }
  gStrong := TObj.Create;
  gRec.Faint := gStrong;
  Check(CopyReadsNil(gRec, gStrong), 25, 'a value parameter''s copy reads nil');
  Check(gRec.Faint = nil, 26, 'and the argument too');
  gStrong := TObj.Create;
  gRec.Faint := gStrong;
  CopyLeft(gRec);
  Check(Count(gStrong) = 1, 27, 'a value parameter does not count');
  Check(FrameUntouched(gStrong), 28, 'the parameter''s copy is forgotten when the routine ends');
  Check(gRec.Faint = nil, 29, 'the argument reads nil');

  { a function result assigned to a variable that is not a local }
  gStrong := TObj.Create;
  gRec := MakeRec(gStrong);
  Check(Count(gStrong) = 1, 30, 'a function result does not count');
  Check(gRec.Faint <> nil, 31, 'the result names the object');
  Check(FrameUntouched(gStrong), 32, 'the result''s temporary is forgotten');
  Check(gRec.Faint = nil, 33, 'the variable reads nil');
  SetLength(gArr, 1);
  gStrong := TObj.Create;
  gArr[0] := MakeRec(gStrong);
  Goes(gStrong, gArr, 34, 'a function result in an element');

  { dynamic arrays }
  gStrong := TObj.Create;
  gArr := nil;
  SetLength(gArr, 1);
  gArr[0].Faint := gStrong;
  for gLoop := 2 to 100 do
    SetLength(gArr, gLoop);
  Check(gArr[0].Faint <> nil, 40, 'grown');
  Goes(gStrong, gArr, 41, 'SetLength growing');

  gStrong := TObj.Create;
  SetLength(gArr, 10);
  FillWeak(gArr, gStrong);
  SetLength(gArr, 3);
  Goes(gStrong, gArr, 45, 'SetLength shrinking');

  gStrong := TObj.Create;
  SetLength(gArr, 6);
  FillWeak(gArr, gStrong);
  Delete(gArr, 1, 2);
  Check(Length(gArr) = 4, 49, 'Delete');
  Goes(gStrong, gArr, 50, 'Delete');

  gStrong := TObj.Create;
  SetLength(gArr, 4);
  FillWeak(gArr, gStrong);
  gRec.Faint := gStrong;
  Insert(gRec, gArr, 1);
  Check(Length(gArr) = 5, 54, 'Insert');
  gRec.Faint := nil;
  Goes(gStrong, gArr, 55, 'Insert');

  gStrong := TObj.Create;
  SetLength(gArr, 3);
  FillWeak(gArr, gStrong);
  SetLength(gOther, 2);
  FillWeak(gOther, gStrong);
  { the array is the destination: the routine may grow it in place }
  gArr := gArr + gOther;
  Check(Length(gArr) = 5, 59, 'Concat');
  gOther := nil;
  Goes(gStrong, gArr, 60, 'appending with +');

  gStrong := TObj.Create;
  SetLength(gArr, 3);
  FillWeak(gArr, gStrong);
  SetLength(gOther, 2);
  FillWeak(gOther, gStrong);
  SetLength(gThird, 2);
  FillWeak(gThird, gStrong);
  gArr := gArr + gOther + gThird;
  Check(Length(gArr) = 7, 64, 'three');
  gOther := nil;
  gThird := nil;
  Goes(gStrong, gArr, 65, 'appending three with +');

  { Concat builds into a temporary }
  gStrong := TObj.Create;
  SetLength(gArr, 2);
  FillWeak(gArr, gStrong);
  SetLength(gOther, 2);
  FillWeak(gOther, gStrong);
  gArr := Concat(gArr, gOther, gArr);
  Check(Length(gArr) = 6, 95, 'Concat');
  gOther := nil;
  Goes(gStrong, gArr, 96, 'Concat');

  gStrong := TObj.Create;
  SetLength(gArr, 3);
  FillWeak(gArr, gStrong);
  gOther := Copy(gArr);
  Check(Count(gStrong) = 1, 69, 'Copy does not count');
  gArr := nil;
  Goes(gStrong, gOther, 70, 'Copy');

  { a record nested in a record and in a static array }
  gStrong := TObj.Create;
  gNest.Inner.Faint := gStrong;
  gNest.Pair[1].Faint := gStrong;
  gNestCopy := gNest;
  Check(Count(gStrong) = 1, 75, 'nested fields do not count');
  gStrong := nil;
  Check((gNest.Inner.Faint = nil) and (gNest.Pair[1].Faint = nil) and
    (gNestCopy.Inner.Faint = nil) and (gNestCopy.Pair[1].Faint = nil), 76, 'nested fields read nil');

  { a record in a class }
  gStrong := TObj.Create;
  gHolder := THolder.Create;
  gHolder.Rec.Faint := gStrong;
  Check(Count(gStrong) = 1, 80, 'a record field of a class does not count');
  gStrong := nil;
  Check(gHolder.Rec.Faint = nil, 81, 'it reads nil');
  gStrong := TObj.Create;
  gHolder.Rec.Faint := gStrong;
  gHolder.Free;
  gArr := nil;
  Goes(gStrong, gArr, 82, 'a freed holder');

  { Default }
  gStrong := TObj.Create;
  SetLength(gArr, 2);
  FillWeak(gArr, gStrong);
  gArr[0] := Default(TRec);
  Check(gArr[0].Faint = nil, 90, 'Default clears it');
  Goes(gStrong, gArr, 91, 'after Default');

  { a finalizer run while the array shrinks registers a weak reference in an
    element that stays: what stays must then be copied, not moved }
  gArr := nil;
  gReentRef := TObj.Create;
  SetLength(gReentArr, 2);
  gReentArr[1].Tag := 99;
  SetLength(gReentArr, 1);
  Check(gReentArr[0].Faint <> nil, 100, 'the finalizer stored it');
  Check(Count(gReentRef) = 1, 101, 'not counted');
  gReentRef := nil;
  Check(gReentArr[0].Faint = nil, 102, 'SetLength after a finalizer: it reads nil');
  Check(FreedUntouched, 103, 'SetLength after a finalizer: nothing written into freed memory');

  gReentRef := TObj.Create;
  SetLength(gReentArr, 3);
  gReentArr[1].Tag := 99;
  Delete(gReentArr, 1, 1);
  Check(gReentArr[0].Faint <> nil, 104, 'the finalizer stored it');
  gReentRef := nil;
  Check(gReentArr[0].Faint = nil, 105, 'Delete after a finalizer: it reads nil');
  Check(FreedUntouched, 106, 'Delete after a finalizer: nothing written into freed memory');
  gReentArr := nil;
  Writeln('ok');
end.
