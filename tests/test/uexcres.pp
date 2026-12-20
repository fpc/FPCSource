{ A memory manager for the ReserveExceptionEntries tests that fails every allocation on request. }
unit uexcres;

{$mode objfpc}

interface

type
  TFailMode = (fmNone, fmNil, fmRunError);

  TResObj = class
  end;

var
  // How allocations fail: fmNil returns nil, fmRunError calls ErrorProc with 203; fmNone lets them through.
  FailMode: TFailMode;

// Installs the manager; aWithTryGetMem gives it a TryGetMem that returns nil while allocations fail.
procedure InstallFailingManager(aWithTryGetMem: Boolean);

implementation

var
  gOld: TMemoryManager;


// Fails an allocation as FailMode says.
function Fail: Pointer;

begin
  if (FailMode=fmRunError) and Assigned(ErrorProc) then
    ErrorProc(203,nil,nil);
  Result:=nil;
end;


// Returns gOld's block of aSize bytes, or fails.
function ResGetMem(aSize: PtrUInt): Pointer;

begin
  if FailMode<>fmNone then
    Result:=Fail
  else
    Result:=gOld.GetMem(aSize);
end;


// Returns gOld's cleared block of aSize bytes, or fails.
function ResAllocMem(aSize: PtrUInt): Pointer;

begin
  if FailMode<>fmNone then
    Result:=Fail
  else
    Result:=gOld.AllocMem(aSize);
end;


// Resizes aPtr with gOld, or fails and leaves it.
function ResReAllocMem(var aPtr: Pointer; aSize: PtrUInt): Pointer;

begin
  if FailMode<>fmNone then
    Result:=Fail
  else
    Result:=gOld.ReAllocMem(aPtr,aSize);
end;


// Returns gOld's block of aSize bytes, or nil while allocations fail.
function ResTryGetMem(aSize: PtrUInt): Pointer;

begin
  if FailMode<>fmNone then
    Result:=nil
  else
    Result:=gOld.GetMem(aSize);
end;


// Lets allocations through from the exit procedures on.
procedure StopFailing;

begin
  FailMode:=fmNone;
end;


procedure InstallFailingManager(aWithTryGetMem: Boolean);

var
  lNew: TMemoryManager;

begin
  GetMemoryManager(gOld);
  lNew:=gOld;
  lNew.GetMem:=@ResGetMem;
  lNew.AllocMem:=@ResAllocMem;
  lNew.ReAllocMem:=@ResReAllocMem;
  if aWithTryGetMem then
    lNew.TryGetMem:=@ResTryGetMem
  else
    lNew.TryGetMem:=nil;
  SetMemoryManager(lNew);
end;


initialization
  AddExitProc(@StopFailing);
end.
