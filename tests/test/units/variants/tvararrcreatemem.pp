{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ %skipcpu=jvm }
{ When the allocation of VarArrayCreate's table of bounds raised, the finally
  that frees the table was handed a pointer that had never been set: the
  allocation sat inside the try.  A memory manager here refuses that one
  allocation with EOutOfMemory, as the heap does when it runs out and
  SysUtils is loaded.  The stack is filled with a pattern first; a free of
  the pattern's value is counted and not passed on, every other free is
  passed on.  Where the unset pointer does not take its value from the
  filled stack, the test cannot see the defect. }
program tvararrcreatemem;

{$mode objfpc}

uses
  sysutils, variants;

var
  gOld: TMemoryManager;
  gPattern: Pointer;
  gFailSize: PtrUInt;
  gFailedSize: PtrUInt;
  gPatternFrees: LongInt;
  gSink: LongInt;

function HookGetMem(aSize: PtrUInt): Pointer;
begin
  if (gFailSize <> 0) and (aSize = gFailSize) then
    begin
      gFailSize := 0;
      gFailedSize := aSize;
      raise EOutOfMemory.Create('refused by the test');
    end;
  Result := gOld.GetMem(aSize);
end;

function HookFreeMem(p: Pointer): PtrUInt;
begin
  if p = gPattern then
    begin
      Inc(gPatternFrees);
      Result := 0;
    end
  else
    Result := gOld.FreeMem(p);
end;

function HookFreeMemSize(p: Pointer; aSize: PtrUInt): PtrUInt;
begin
  if p = gPattern then
    begin
      Inc(gPatternFrees);
      Result := 0;
    end
  else
    Result := gOld.FreeMemSize(p, aSize);
end;

{ fills stack storage below the caller, which the next call's frame can
  reuse, with the pattern }
procedure DirtyStack; noinline;
var
  lBytes: array[0..4095] of Byte;
  lIdx: LongInt;
begin
  FillChar(lBytes, SizeOf(lBytes), $5A);
  for lIdx := 0 to High(lBytes) do
    Inc(gSink, lBytes[lIdx]);
end;

procedure Check(aCase: LongInt; aOk: Boolean);
begin
  if not aOk then
    begin
      WriteLn('failed: case ', aCase);
      Halt(aCase);
    end;
end;

var
  lHook: TMemoryManager;
  lV: Variant;
  lCaught: string;
begin
  FillChar(gPattern, SizeOf(gPattern), $5A);
  lV := VarArrayCreate([0, 3, 1, 2], varInteger);
  Check(1, VarArrayDimCount(lV) = 2);
  Check(2, (VarArrayLowBound(lV, 1) = 0) and (VarArrayHighBound(lV, 1) = 3));
  Check(3, (VarArrayLowBound(lV, 2) = 1) and (VarArrayHighBound(lV, 2) = 2));
  lV := Unassigned;

  GetMemoryManager(gOld);
  lHook := gOld;
  lHook.GetMem := @HookGetMem;
  lHook.FreeMem := @HookFreeMem;
  lHook.FreeMemSize := @HookFreeMemSize;
  lCaught := '';
  SetMemoryManager(lHook);
  try
    try
      DirtyStack;
      gFailSize := 2 * SizeOf(TVarArrayBound);
      lV := VarArrayCreate([0, 3, 1, 2], varInteger);
    except
      on E: Exception do
        lCaught := E.ClassName;
    end;
  finally
    gFailSize := 0;
    SetMemoryManager(gOld);
  end;

  { the refusal reached the table's allocation }
  Check(4, gFailedSize = 2 * SizeOf(TVarArrayBound));
  Check(5, lCaught = 'EOutOfMemory');
  Check(6, gPatternFrees = 0);
  Check(7, VarIsEmpty(lV));
  WriteLn('ok');
end.
