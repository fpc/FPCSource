{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    The control blocks of the interface references with System.WeakAttribute.
    A weak reference holds a pointer to a TWeakRefBlock (objpas.inc), or nil.
    The blocks of an object are listed in the side record its tagged monitor
    slot points to. The lock guards creating, unlinking and clearing blocks;
    reads of Target and changes of WeakCount take no lock.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$if not defined(CPUI386) and not defined(CPUX86_64)}
  {$define WEAKREF_NEEDS_BARRIERS}
{$endif}

var
  WeakRefLock : longint;


// Takes the lock that guards the structure of the block lists.
procedure WeakRefLockAcquire;
  begin
    while InterlockedCompareExchange(WeakRefLock,1,0)<>0 do
{$ifdef FPC_HAS_FEATURE_THREADING}
      ThreadSwitch
{$endif}
      ;
{$ifdef WEAKREF_NEEDS_BARRIERS}
    ReadWriteBarrier;
{$endif}
  end;


// Gives the lock back.
procedure WeakRefLockRelease;
  begin
{$ifdef WEAKREF_NEEDS_BARRIERS}
    ReadWriteBarrier;
{$endif}
    InterlockedExchange(WeakRefLock,0);
  end;


// Takes one more count on aBlock, unless its count already dropped to zero.
function WeakRefTryRetain(aBlock: PWeakRefBlock): boolean;
  var
    lCount : longint;
  begin
    repeat
      lCount:=aBlock^.WeakCount;
      if lCount<=0 then
        exit(false);
    until InterlockedCompareExchange(aBlock^.WeakCount,lCount+1,lCount)=lCount;
    result:=true;
  end;


// Returns the block of the interface aIntf, with one count for the caller.
function WeakRefAcquireBlock(aIntf: pointer): PWeakRefBlock;
  var
    lObj : TObject;
    lSlotAddr : PPointer;
    lSlot : pointer;
    lSide,
    lNewSide : PWeakRefSide;
    lBlock,
    lNewBlock : PWeakRefBlock;
  begin
    lObj:=nil;
    if IUnknown(aIntf).QueryInterface(IObjectInstance,lObj)<>S_OK then
      lObj:=nil;
    lNewBlock:=nil;
    lNewSide:=nil;
    result:=nil;
    if lObj<>nil then
      begin
        lSlotAddr:=lObj.MonitorSlot;
        repeat
          WeakRefLockAcquire;
          lSlot:=lSlotAddr^;
          lSide:=nil;
          if (PtrUInt(lSlot) and 1)<>0 then
            begin
              lSide:=PWeakRefSide(lSlot-1);
              lBlock:=lSide^.Blocks;
              while assigned(lBlock) do
                begin
                  if (lBlock^.Target=aIntf) and WeakRefTryRetain(lBlock) then
                    begin
                      result:=lBlock;
                      break;
                    end;
                  lBlock:=lBlock^.Next;
                end;
            end;
          if assigned(result) then
            begin
              WeakRefLockRelease;
              break;
            end;
          { memory is allocated outside the lock }
          if (lNewBlock=nil) or
             ((lSide=nil) and (lNewSide=nil)) then
            begin
              WeakRefLockRelease;
              if lNewBlock=nil then
                lNewBlock:=GetMem(SizeOf(TWeakRefBlock));
              if (lSide=nil) and (lNewSide=nil) then
                lNewSide:=GetMem(SizeOf(TWeakRefSide));
              continue;
            end;
          if lSide=nil then
            begin
              lNewSide^.MonitorData:=lSlot;
              lNewSide^.Blocks:=nil;
{$ifdef WEAKREF_NEEDS_BARRIERS}
              { GetMonitorData reads the record without the lock }
              WriteBarrier;
{$endif}
              { the monitor can install its data concurrently }
              if InterlockedCompareExchange(lSlotAddr^,pointer(lNewSide)+1,lSlot)<>lSlot then
                begin
                  WeakRefLockRelease;
                  continue;
                end;
              lSide:=lNewSide;
              lNewSide:=nil;
            end;
          lNewBlock^.Target:=aIntf;
          lNewBlock^.Instance:=pointer(lObj);
          lNewBlock^.WeakCount:=1;
          lNewBlock^.Next:=lSide^.Blocks;
          lSide^.Blocks:=lNewBlock;
          result:=lNewBlock;
          lNewBlock:=nil;
          WeakRefLockRelease;
          break;
        until false;
        if assigned(lNewBlock) then
          FreeMem(lNewBlock);
        if assigned(lNewSide) then
          FreeMem(lNewSide);
      end
    else
      begin
        { an interface that does not answer for its object is never cleared }
        result:=GetMem(SizeOf(TWeakRefBlock));
        result^.Target:=aIntf;
        result^.Instance:=nil;
        result^.WeakCount:=1;
        result^.Next:=nil;
      end;
  end;


// Gives up one count on aBlock, and frees the block when it was the last one.
procedure WeakRefReleaseBlock(aBlock: PWeakRefBlock);
  var
    lLink : ^PWeakRefBlock;
  begin
    if InterlockedDecrement(aBlock^.WeakCount)<>0 then
      exit;
    { Instance only changes from an object to nil }
    if assigned(aBlock^.Instance) then
      begin
        WeakRefLockAcquire;
        if assigned(aBlock^.Instance) then
          begin
            lLink:=@PWeakRefSide(TObject(aBlock^.Instance).MonitorSlot^-1)^.Blocks;
            while lLink^<>aBlock do
              lLink:=@lLink^^.Next;
            lLink^:=aBlock^.Next;
          end;
        WeakRefLockRelease;
      end;
    FreeMem(aBlock);
  end;


// Makes the weak references to the object with the tagged monitor slot aSlot read nil.
procedure WeakRefObjectDestroyed(aSlot: PPointer);
  var
    lSide : PWeakRefSide;
    lBlock : PWeakRefBlock;
  begin
    WeakRefLockAcquire;
    lSide:=PWeakRefSide(aSlot^-1);
    lBlock:=lSide^.Blocks;
    while assigned(lBlock) do
      begin
        lBlock^.Target:=nil;
        lBlock^.Instance:=nil;
        lBlock:=lBlock^.Next;
      end;
    aSlot^:=lSide^.MonitorData;
    WeakRefLockRelease;
    FreeMem(lSide);
  end;


// Stores the interface aIntf in the weak reference aRef.
procedure WeakRefAssign(var aRef: pointer; aIntf: pointer);
  var
    lOld : PWeakRefBlock;
  begin
    lOld:=aRef;
    if assigned(aIntf) and assigned(lOld) and (lOld^.Target=aIntf) then
      exit;
    if assigned(aIntf) then
      aRef:=WeakRefAcquireBlock(aIntf)
    else
      aRef:=nil;
    if assigned(lOld) then
      WeakRefReleaseBlock(lOld);
  end;


// Stores the interface S in the weak reference D.
procedure fpc_weak_intf_assign(var D: pointer; const S: pointer);[public,alias: 'FPC_WEAK_INTF_ASSIGN']; compilerproc;
  begin
    WeakRefAssign(D,S);
  end;


// Finalize(D, Count) of one weak reference.
procedure fpc_weak_intf_finalize(var D: pointer; Count: SizeInt);[public,alias: 'FPC_WEAK_INTF_FINALIZE']; compilerproc;
  var
    lOld : PWeakRefBlock;
  begin
    if Count<=0 then
      exit;
    lOld:=D;
    D:=nil;
    if assigned(lOld) then
      WeakRefReleaseBlock(lOld);
  end;


class operator TWeakInterfaceRef.Initialize(var aRef: TWeakInterfaceRef);
  begin
    aRef.Block:=nil;
  end;


class operator TWeakInterfaceRef.Finalize(var aRef: TWeakInterfaceRef);
  var
    lOld : PWeakRefBlock;
  begin
    lOld:=aRef.Block;
    aRef.Block:=nil;
    if assigned(lOld) then
      WeakRefReleaseBlock(lOld);
  end;


class operator TWeakInterfaceRef.AddRef(var aRef: TWeakInterfaceRef);
  begin
    if assigned(aRef.Block) then
      InterlockedIncrement(PWeakRefBlock(aRef.Block)^.WeakCount);
  end;


class operator TWeakInterfaceRef.Copy(constref aSrc: TWeakInterfaceRef; var aDst: TWeakInterfaceRef);
  var
    lOld : PWeakRefBlock;
  begin
    if aSrc.Block=aDst.Block then
      exit;
    if assigned(aSrc.Block) then
      InterlockedIncrement(PWeakRefBlock(aSrc.Block)^.WeakCount);
    lOld:=aDst.Block;
    aDst.Block:=aSrc.Block;
    if assigned(lOld) then
      WeakRefReleaseBlock(lOld);
  end;


class procedure TWeakInterfaceRef.Assign(var aField: Pointer; aValue: Pointer);
  begin
    WeakRefAssign(aField,aValue);
  end;


class function TWeakInterfaceRef.Read(const aField: Pointer): Pointer;
  begin
    if assigned(aField) then
      result:=PWeakRefBlock(aField)^.Target
    else
      result:=nil;
  end;


{$ifdef FPC_HAS_FEATURE_RTTI}
// Returns whether the init information aInfo lists a TWeakInterfaceRef at aOffset.
function WeakRefInInitInfo(aInfo: PRecordInfoInit; aOffset: PtrUInt): boolean;
  var
    lWeakInfo : PRecordInfoInit;
    lElement : PRecordElement;
    i : longint;
  begin
    result:=false;
    lWeakInfo:=RTTIRecordInfoInit(TypeInfo(TWeakInterfaceRef));
    lElement:=AlignTypeData(Pointer(@aInfo^.Count)+SizeOf(aInfo^.Count));
    for i:=aInfo^.Count downto 1 do
      begin
        if (lElement^.Offset=aOffset) and
           (PTypeKind(lElement^.TypeInfo^)^=tkRecord) and
           (RTTIRecordInfoInit(lElement^.TypeInfo^)=lWeakInfo) then
          exit(true);
        inc(lElement);
      end;
  end;
{$endif FPC_HAS_FEATURE_RTTI}


class function TWeakInterfaceRef.IsFieldOf(aInstance: TObject; aOffset: PtrUInt): Boolean;
  var
    lVmt : PVmt;
    lTable : pointer;
  begin
    result:=false;
{$ifdef FPC_HAS_FEATURE_RTTI}
    if aInstance=nil then
      exit;
    lVmt:=PVmt(aInstance.ClassType);
    while lVmt<>nil do
      begin
        lTable:=lVmt^.vInitTable;
        if assigned(lTable) and
           WeakRefInInitInfo(aligntoqword(lTable+2+PByte(lTable)[1]),aOffset) then
          exit(true);
        lVmt:=lVmt^.vParent;
      end;
{$endif FPC_HAS_FEATURE_RTTI}
  end;


class function TWeakInterfaceRef.IsFieldOfRecord(aTypeInfo: Pointer; aOffset: PtrUInt): Boolean;
  begin
    result:=false;
{$ifdef FPC_HAS_FEATURE_RTTI}
    if assigned(aTypeInfo) and
       (PTypeKind(aTypeInfo)^ in [tkRecord,tkObject]) then
      result:=WeakRefInInitInfo(RTTIRecordInfoInit(aTypeInfo),aOffset);
{$endif FPC_HAS_FEATURE_RTTI}
  end;
