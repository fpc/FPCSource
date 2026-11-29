{ Worker threads that allocate until the finalization of this unit stops them }

unit uw42106;

{$mode objfpc}

interface

// Starts the worker threads
procedure StartWorkers;

implementation

const
  cWorkers = 4;
  cBlocks = 64;

var
  gStop: boolean;
  gThreads: array[0..cWorkers - 1] of TThreadID;


// Allocates and frees blocks of varying size until gStop is set
function Worker(aParam: Pointer): PtrInt;

var
  lBlocks: array[0..cBlocks - 1] of Pointer;
  lIndex, lRound: Integer;
begin
  lRound := PtrInt(aParam);
  while not gStop do
    begin
    for lIndex := 0 to cBlocks - 1 do
      GetMem(lBlocks[lIndex], 16 + (lIndex * 7 + lRound) mod 200);
    for lIndex := cBlocks - 1 downto 0 do
      if odd(lIndex) then
        FreeMem(lBlocks[lIndex]);
    for lIndex := 0 to cBlocks - 1 do
      if not odd(lIndex) then
        FreeMem(lBlocks[lIndex]);
    Inc(lRound);
    end;
  Result := 0;
end;


procedure StartWorkers;

var
  lIndex: Integer;
begin
  for lIndex := 0 to cWorkers - 1 do
    gThreads[lIndex] := BeginThread(@Worker, Pointer(PtrInt(lIndex)));
end;


// Allocates and frees aCount blocks in the calling thread
procedure AllocateBlocks(aCount: Integer);

var
  lBlock: Pointer;
  lIndex: Integer;
begin
  for lIndex := 1 to aCount do
    begin
    GetMem(lBlock, lIndex mod 500 + 1);
    FreeMem(lBlock);
    end;
end;


// Allocates while the workers still run, then stops and joins them
procedure StopWorkers;

var
  lIndex: Integer;
begin
  AllocateBlocks(200000);
  gStop := True;
  for lIndex := 0 to cWorkers - 1 do
    WaitForThreadTerminate(gThreads[lIndex], 0);
end;


finalization
  StopWorkers;
end.
