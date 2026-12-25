{ %skipcpu=jvm }
{ AnsiUpperCase and AnsiLowerCase release their temporary strings when one of
  their allocations raises an exception }
program tansicaseleak;

{$mode objfpc}{$h+}

uses
{$ifdef unix}
  cwstring,
{$endif}
  SysUtils;

type
  TCaseFunc = function(const s: string): string;
  ENoMemory = class(Exception);

var
  OldManager: TMemoryManager;
  Blocks: Integer;
  { the allocation that fails, counted down; 0: none }
  FailAt: Integer;


procedure CountAllocation;

begin
  if FailAt=0 then
    exit;
  Dec(FailAt);
  if FailAt=0 then
    raise ENoMemory.Create('no memory');
end;


function TestGetMem(aSize: PtrUInt): Pointer;

begin
  CountAllocation;
  Result:=OldManager.GetMem(aSize);
  Inc(Blocks);
end;


function TestAllocMem(aSize: PtrUInt): Pointer;

begin
  CountAllocation;
  Result:=OldManager.AllocMem(aSize);
  Inc(Blocks);
end;


function TestFreeMem(aBlock: Pointer): PtrUInt;

begin
  if aBlock<>nil then
    Dec(Blocks);
  Result:=OldManager.FreeMem(aBlock);
end;


function TestFreeMemSize(aBlock: Pointer; aSize: PtrUInt): PtrUInt;

begin
  if aBlock<>nil then
    Dec(Blocks);
  Result:=OldManager.FreeMemSize(aBlock,aSize);
end;


function TestReAllocMem(var aBlock: Pointer; aSize: PtrUInt): Pointer;

begin
  CountAllocation;
  if aBlock=nil then
    Inc(Blocks);
  if aSize=0 then
    Dec(Blocks);
  Result:=OldManager.ReAllocMem(aBlock,aSize);
end;


{ fails the first allocation, then the second one, until none is left to fail }
function Leaks(aFunc: TCaseFunc; const aText: string): Integer;

var
  lBefore, lNr: Integer;
  lDone: Boolean;

begin
  Result:=0;
  lNr:=0;
  repeat
    Inc(lNr);
    lDone:=False;
    lBefore:=Blocks;
    FailAt:=lNr;
    try
      aFunc(aText);
      lDone:=FailAt>0;
    except
      on ENoMemory do
        ;
    end;
    FailAt:=0;
    if Blocks<>lBefore then
      begin
        writeln('allocation ',lNr,' fails: ',Blocks-lBefore,' blocks left');
        Inc(Result);
      end;
  until lDone or (lNr=100);
  if (lNr=1) or not lDone then
    begin
      writeln('no allocation failed, or too many: ',lNr);
      Inc(Result);
    end;
end;


var
  lManager: TMemoryManager;
  lText: string;
  lFailures: Integer;

begin
  lText:='a text with '+IntToStr(ParamCount)+' parameters';
  { what is allocated once per program stays allocated }
  AnsiUpperCase(lText);
  AnsiLowerCase(lText);
  GetMemoryManager(OldManager);
  lManager:=OldManager;
  lManager.GetMem:=@TestGetMem;
  lManager.AllocMem:=@TestAllocMem;
  lManager.FreeMem:=@TestFreeMem;
  lManager.FreeMemSize:=@TestFreeMemSize;
  lManager.ReAllocMem:=@TestReAllocMem;
  SetMemoryManager(lManager);
  lFailures:=Leaks(@AnsiUpperCase,lText)+Leaks(@AnsiLowerCase,lText);
  SetMemoryManager(OldManager);
  if lFailures<>0 then
    halt(1);
  writeln('ok');
end.
