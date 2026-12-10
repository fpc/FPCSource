{ %skiptarget=$nothread,amiga,amstradcpc,aros,atari,beos,embedded,emx,freertos,gba,go32v2,haiku,human68k,java,macosclassic,morphos,msdos,msxdos,nds,netware,netwlibc,os2,palmos,ps1,sinclairql,symbian,watcom,wdosx,wii,win16,zxspectrum }
{ Threads that each store, replace and clear [Weak] references to their own
  objects and destroy objects and holders, all at once: every reference
  reads nil after its object, none is disturbed by another thread's. And an
  object whose last count another thread gives up: the reference registered
  here reads nil once that thread has ended. }
program tweak6;

{$mode delphi}
{$modeswitch prefixedattributes}

{$ifdef unix}
uses
  cthreads;
{$endif}

type
  IPing = interface
    ['{6E0C4A52-91D3-4F7B-A8C5-2D3E4F5A6B06}']
    function Ping: LongInt;
  end;

  TObj = class(TInterfacedObject, IPing)
    function Ping: LongInt;
  end;

  THolder = class
    [Weak] Faint: IPing;
    [Weak] Other: IPing;
  end;

const
  cThreads = 4;
  cRounds = 20000;
  cKept = 64;

var
  gErrors: LongInt = 0;
  gDone: LongInt = 0;

function TObj.Ping: LongInt;
begin
  Result := 42;
end;

function Work(aParam: Pointer): PtrInt;
var
  lHolders: array[0..cKept - 1] of THolder;
  lObjs: array[0..cKept - 1] of TObj;
  lRound, lSlot, lWrong: LongInt;
begin
  lWrong := 0;
  for lSlot := 0 to cKept - 1 do
    begin
      lHolders[lSlot] := THolder.Create;
      lObjs[lSlot] := nil;
    end;
  for lRound := 0 to cRounds - 1 do
    begin
      lSlot := (lRound * 7 + PtrInt(aParam)) mod cKept;
      if Assigned(lObjs[lSlot]) then
        begin
          { the object goes: both references to it read nil }
          if lObjs[lSlot]._Release <> 0 then
            Inc(lWrong);
          lObjs[lSlot] := nil;
          if Assigned(lHolders[lSlot].Faint) or
             Assigned(lHolders[(lSlot + 1) mod cKept].Other) then
            Inc(lWrong);
        end
      else
        begin
          lObjs[lSlot] := TObj.Create;
          lObjs[lSlot]._AddRef;
          lHolders[lSlot].Faint := lObjs[lSlot];
          lHolders[(lSlot + 1) mod cKept].Other := lObjs[lSlot];
          if lHolders[lSlot].Faint.Ping <> 42 then
            Inc(lWrong);
          if lObjs[lSlot].RefCount <> 1 then
            Inc(lWrong);
        end;
      { a holder goes and comes back now and then }
      if lRound mod 5 = 0 then
        begin
          lSlot := (lRound div 5) mod cKept;
          lHolders[lSlot].Free;
          lHolders[lSlot] := THolder.Create;
          if Assigned(lObjs[lSlot]) then
            lHolders[lSlot].Faint := lObjs[lSlot];
        end;
    end;
  for lSlot := 0 to cKept - 1 do
    begin
      if Assigned(lObjs[lSlot]) and (lObjs[lSlot]._Release <> 0) then
        Inc(lWrong);
      if Assigned(lHolders[lSlot].Faint) then
        Inc(lWrong);
      lHolders[lSlot].Free;
    end;
  InterlockedExchangeAdd(gErrors, lWrong);
  InterlockedIncrement(gDone);
  Result := 0;
end;

{ gives up the last count of the object it is handed }
function LastRelease(aParam: Pointer): PtrInt;
begin
  Result := TObj(aParam)._Release;
end;

var
  gIndex: LongInt;
  gIds: array[0..cThreads - 1] of TThreadID;
  gId: TThreadID;
  gHolder: THolder;
  gObj: TObj;
begin
  for gIndex := 0 to cThreads - 1 do
    begin
      gIds[gIndex] := BeginThread(@Work, Pointer(PtrInt(gIndex * 3)));
      if gIds[gIndex] = TThreadID(0) then
        begin
          Writeln('thread ', gIndex, ' not started');
          Halt(2);
        end;
    end;
  { while they run: an object destroyed by another thread, many times }
  gHolder := THolder.Create;
  for gIndex := 1 to 500 do
    begin
      gObj := TObj.Create;
      gObj._AddRef;
      gHolder.Faint := gObj;
      gId := BeginThread(@LastRelease, gObj);
      if gId = TThreadID(0) then
        begin
          Writeln('releasing thread not started');
          Halt(2);
        end;
      if WaitForThreadTerminate(gId, 0) <> 0 then
        InterlockedIncrement(gErrors);
      CloseThread(gId);
      if Assigned(gHolder.Faint) then
        InterlockedIncrement(gErrors);
    end;
  gHolder.Free;
  for gIndex := 0 to cThreads - 1 do
    begin
      WaitForThreadTerminate(gIds[gIndex], 0);
      CloseThread(gIds[gIndex]);
    end;
  if (gDone <> cThreads) or (gErrors <> 0) then
    begin
      Writeln('threads done ', gDone, ', wrong ', gErrors);
      Halt(1);
    end;
  Writeln('ok');
end.
