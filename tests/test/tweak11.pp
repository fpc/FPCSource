{ %skiptarget=amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ A TList<T> of records with an interface field carrying
  System.WeakAttribute keeps every element's weak reference working through
  Insert, InsertRange, Delete, DeleteRange, Extract and Move: once the object
  is destroyed every element reads nil, and nothing is written into memory
  the list gave back (a memory manager that never reuses a block fills it
  when it is freed). }
program tweak11;

{$mode delphi}
{$modeswitch prefixedattributes}

uses
  Generics.Collections;

type
  IPing = interface
    ['{8A1C4E77-2B3D-4C5E-9F60-7A8B9C0D1E2F}']
    function Refs: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    function Refs: LongInt;
  end;

  TRec = record
    [Weak] Faint: IPing;
    Tag: LongInt;
  end;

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

function Rec(const aRef: IPing; aTag: LongInt): TRec;
begin
  Result.Faint := aRef;
  Result.Tag := aTag;
end;

{ fills a list with Count records naming aRef, tagged 0..Count-1 }
procedure Fill(aList: TList<TRec>; aCount: LongInt; const aRef: IPing);
var
  lIdx: LongInt;
begin
  aList.Clear;
  for lIdx := 0 to aCount - 1 do
    aList.Add(Rec(aRef, lIdx));
end;

procedure Goes(var aStrong: IPing; aList: TList<TRec>; aCode: LongInt; const aWhat: string);
var
  lIdx: LongInt;
  lAllNil: Boolean;
begin
  Check(aStrong.Refs = 1, aCode, aWhat + ': not counted');
  aStrong := nil;
  lAllNil := True;
  for lIdx := 0 to aList.Count - 1 do
    if aList[lIdx].Faint <> nil then
      lAllNil := False;
  Check(lAllNil, aCode + 1, aWhat + ': the elements read nil');
  Check(FreedUntouched, aCode + 2, aWhat + ': nothing written into freed memory');
end;

var
  gList: TList<TRec>;
  gStrong, gOther: IPing;
  gTaken: TRec;
  gIdx: LongInt;
  gAllSet: Boolean;
begin
  InstallKeepingManager;
  gList := TList<TRec>.Create;

  gStrong := TObj.Create;
  Fill(gList, 5, gStrong);
  gList.Insert(1, Rec(gStrong, 10));
  gList.Insert(0, Rec(gStrong, 11));
  Check((gList.Count = 7) and (gList[0].Tag = 11) and (gList[2].Tag = 10), 1, 'Insert');
  Goes(gStrong, gList, 2, 'Insert');

  gStrong := TObj.Create;
  Fill(gList, 5, gStrong);
  gList.InsertRange(2, [Rec(gStrong, 20), Rec(gStrong, 21)]);
  Check((gList.Count = 7) and (gList[2].Tag = 20) and (gList[4].Tag = 2), 6, 'InsertRange');
  Goes(gStrong, gList, 7, 'InsertRange');

  gStrong := TObj.Create;
  Fill(gList, 6, gStrong);
  gList.Delete(1);
  Check((gList.Count = 5) and (gList[1].Tag = 2), 11, 'Delete');
  Goes(gStrong, gList, 12, 'Delete');

  gStrong := TObj.Create;
  Fill(gList, 8, gStrong);
  gList.DeleteRange(2, 3);
  Check((gList.Count = 5) and (gList[2].Tag = 5), 16, 'DeleteRange');
  Goes(gStrong, gList, 17, 'DeleteRange');

  { the removed records name one object, the others another: when the first
    goes, nothing that names the second may change }
  gStrong := TObj.Create;
  gOther := TObj.Create;
  Fill(gList, 8, gOther);
  for gIdx := 2 to 4 do
    gList[gIdx] := Rec(gStrong, gList[gIdx].Tag);
  gList.DeleteRange(2, 3);
  Check(gStrong.Refs = 1, 34, 'DeleteRange of another object''s records: not counted');
  gStrong := nil;
  gAllSet := True;
  for gIdx := 0 to gList.Count - 1 do
    if gList[gIdx].Faint = nil then
      gAllSet := False;
  Check(gAllSet, 35, 'DeleteRange: the records naming the other object are untouched');
  Goes(gOther, gList, 36, 'DeleteRange, the other object');

  gStrong := TObj.Create;
  Fill(gList, 5, gStrong);
  gTaken := gList.ExtractIndex(1);
  Check((gList.Count = 4) and (gList[1].Tag = 2) and (gTaken.Tag = 1), 21, 'ExtractIndex');
  Goes(gStrong, gList, 22, 'ExtractIndex');
  Check(gTaken.Faint = nil, 25, 'the extracted record reads nil');

  gStrong := TObj.Create;
  Fill(gList, 6, gStrong);
  gList.Move(1, 4);
  Check((gList[4].Tag = 1) and (gList[1].Tag = 2), 26, 'Move up');
  gList.Move(5, 0);
  { 0 2 3 4 1 5, then 5 0 2 3 4 1 }
  Check((gList[0].Tag = 5) and (gList[1].Tag = 0) and (gList[5].Tag = 1), 27, 'Move down');
  Goes(gStrong, gList, 28, 'Move');

  gStrong := TObj.Create;
  Fill(gList, 3, gStrong);
  gList.Capacity := 100;
  Goes(gStrong, gList, 31, 'a larger capacity');

  gList.Free;
  Writeln('ok');
end.
