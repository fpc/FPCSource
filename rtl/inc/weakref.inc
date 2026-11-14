{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    The interface references that carry System.WeakAttribute: which
    object each one names, so that they read nil once it is destroyed.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$ifdef FPC_HAS_FEATURE_CLASSES}

{ Every reference that names an object has one entry, found by the address
  of the reference (when it is assigned again or its holder is finalized)
  and by the object (when that is destroyed). The entries and both tables
  come from the operating system where the heap has such an allocator, not
  from the program's memory manager. Memory is asked for and given back
  outside the lock only, and destroying an object or finalizing a reference
  asks for none. }

type
  PWeakRefEntry = ^TWeakRefEntry;
  PPWeakRefEntry = ^PWeakRefEntry;
  TWeakRefEntry = record
    Ref : PPointer;             { where the reference is stored }
    Obj : Pointer;              { the object it names }
    NextOfRef,                  { the next entry of its Ref's hash, or the next unused one }
    NextOfObj : PWeakRefEntry;  { the next entry of its Obj's hash }
  end;

const
  { all powers of two }
  WeakRefFirstBuckets = 256;
  WeakRefBlockEntries = 1024;
  { the tables grow no longer than this; beyond it the chains do. Both
    tables are one block, which a 16 bit target must be able to address
    and to clear }
{$ifdef CPU16}
  WeakRefMaxBuckets = 2048;
{$else}
  WeakRefMaxBuckets = 1 shl 24;
{$endif}

{ on x86 the interlocked operations that take and give back the lock order
  memory by themselves; elsewhere a barrier is needed with each }
{$if not defined(CPUI386) and not defined(CPUX86_64)}
  {$define WEAKREF_NEEDS_BARRIERS}
{$endif}

var
  WeakRefLock : longint;
  { the references registered }
  WeakRefCount : PtrUInt;
  { the length of each table, a power of two; 0 before the first reference }
  WeakRefBuckets : PtrUInt;
  { one block: the table by reference, then the table by object }
  WeakRefByRef,
  WeakRefByObj : PPWeakRefEntry;
  WeakRefUnused : PWeakRefEntry;


function WeakRefAlloc(aSize: PtrUInt): pointer;
  begin
{$if declared(SysOSAlloc)}
    result:=SysOSAlloc(aSize);
{$else}
  {$ifdef FPC_HAS_FEATURE_EXCEPTIONS}
    { a memory manager may raise where it has none }
    try
      result:=GetMem(aSize);
    except
      result:=nil;
    end;
  {$else}
    result:=GetMem(aSize);
  {$endif}
{$endif}
  end;


procedure WeakRefDealloc(aBlock: pointer; aSize: PtrUInt);
  begin
{$if not declared(SysOSAlloc)}
    FreeMem(aBlock);
{$elseif defined(HAS_SYSOSFREE)}
    SysOSFree(aBlock,aSize);
{$endif}
  end;


procedure WeakRefAcquire;
  begin
    while InterlockedCompareExchange(WeakRefLock,1,0)<>0 do
{$ifdef FPC_HAS_FEATURE_THREADING}
      ThreadSwitch
{$endif}
      ;
{$ifdef WEAKREF_NEEDS_BARRIERS}
    { what the previous holder wrote is seen from here on }
    ReadWriteBarrier;
{$endif}
  end;


procedure WeakRefRelease;
  begin
{$ifdef WEAKREF_NEEDS_BARRIERS}
    { what was written under the lock is seen by the next holder, and by a
      thread that destroys an object after its barrier (TObject.CleanupInstance) }
    ReadWriteBarrier;
{$endif}
    InterlockedExchange(WeakRefLock,0);
  end;


function WeakRefHash(aKey: pointer; aBuckets: PtrUInt): PtrUInt;
  begin
    result:=PtrUInt(aKey) shr 3;
    result:=(result xor (result shr 9) xor (result shr 17)) and (aBuckets-1);
  end;


{ puts every entry into the tables at aTables, aBuckets long each, which
  become the tables. Called with the lock held; asks for no memory. }
procedure WeakRefUseTables(aTables: PPWeakRefEntry; aBuckets: PtrUInt);
  var
    newbyobj : PPWeakRefEntry;
    e,next : PWeakRefEntry;
    i,h : PtrUInt;
  begin
    newbyobj:=aTables+aBuckets;
    if WeakRefBuckets<>0 then
      for i:=0 to WeakRefBuckets-1 do
        begin
          e:=WeakRefByRef[i];
          while e<>nil do
            begin
              next:=e^.NextOfRef;
              h:=WeakRefHash(e^.Ref,aBuckets);
              e^.NextOfRef:=aTables[h];
              aTables[h]:=e;
              h:=WeakRefHash(e^.Obj,aBuckets);
              e^.NextOfObj:=newbyobj[h];
              newbyobj[h]:=e;
              e:=next;
            end;
        end;
    WeakRefByRef:=aTables;
    WeakRefByObj:=newbyobj;
    WeakRefBuckets:=aBuckets;
  end;


{ forgets the reference stored at aRef, if it is registered. Called with the
  lock held. }
procedure WeakRefForget(aRef: PPointer);
  var
    link : PPWeakRefEntry;
    e : PWeakRefEntry;
  begin
    if WeakRefBuckets=0 then
      exit;
    link:=@WeakRefByRef[WeakRefHash(aRef,WeakRefBuckets)];
    while (link^<>nil) and (link^^.Ref<>aRef) do
      link:=@link^^.NextOfRef;
    e:=link^;
    if e=nil then
      exit;
    link^:=e^.NextOfRef;
    link:=@WeakRefByObj[WeakRefHash(e^.Obj,WeakRefBuckets)];
    while link^<>e do
      link:=@link^^.NextOfObj;
    link^:=e^.NextOfObj;
    e^.NextOfRef:=WeakRefUnused;
    WeakRefUnused:=e;
    dec(WeakRefCount);
  end;


{ aObj is being destroyed: every reference registered to it now reads nil and
  is forgotten (TObject.CleanupInstance calls this again after the code that
  runs while the object is cleaned up, which can register another one) }
procedure WeakRefObjectDestroyed(aObj: pointer);
  var
    link,
    reflink : PPWeakRefEntry;
    e : PWeakRefEntry;
  begin
    if WeakRefCount=0 then
      exit;
    WeakRefAcquire;
    if WeakRefCount<>0 then
      begin
        link:=@WeakRefByObj[WeakRefHash(aObj,WeakRefBuckets)];
        while link^<>nil do
          begin
            e:=link^;
            if e^.Obj<>aObj then
              link:=@e^.NextOfObj
            else
              begin
                link^:=e^.NextOfObj;
                reflink:=@WeakRefByRef[WeakRefHash(e^.Ref,WeakRefBuckets)];
                while reflink^<>e do
                  reflink:=@reflink^^.NextOfRef;
                reflink^:=e^.NextOfRef;
                e^.Ref^:=nil;
                e^.NextOfRef:=WeakRefUnused;
                WeakRefUnused:=e;
                dec(WeakRefCount);
              end;
          end;
      end;
    WeakRefRelease;
  end;


{$if defined(FPC_HAS_FEATURE_RTTI) and defined(FPC_HAS_FEATURE_DYNARRAYS)}
{ whether the storage of the type aTypeInfo describes holds a
  TWeakInterfaceRef; the type is a record, an object or a static array }
function WeakRefInStorage(aTypeInfo: pointer; aWeakInfo: PRecordInfoInit): boolean;
  var
    info : PRecordInfoInit;
    element : PRecordElement;
    i : longint;
  begin
    result:=false;
    case PTypeKind(aTypeInfo)^ of
      tkArray:
        result:=WeakRefInStorage(PArrayInfo(aligntoqword(aTypeInfo+2+PByte(aTypeInfo)[1]))^.ElInfo^,aWeakInfo);
      tkRecord,
      tkObject:
        begin
          info:=RTTIRecordInfoInit(aTypeInfo);
          if info=aWeakInfo then
            begin
              result:=true;
              exit;
            end;
          element:=AlignTypeData(Pointer(@info^.Count)+SizeOf(info^.Count));
          for i:=info^.Count downto 1 do
            begin
              if WeakRefInStorage(element^.TypeInfo^,aWeakInfo) then
                begin
                  result:=true;
                  exit;
                end;
              inc(element);
            end;
        end;
    end;
  end;


{ what dynarr.inc asks before it moves the elements of a dynamic array in
  place: while any reference is registered, an element type that can hold
  one is copied element by element instead }
function WeakRefElementsMustCopy(aElementType: pointer): boolean;
  begin
    result:=(WeakRefCount<>0) and
      (PTypeKind(aElementType)^ in [tkRecord,tkObject,tkArray]) and
      WeakRefInStorage(aElementType,RTTIRecordInfoInit(TypeInfo(TWeakInterfaceRef)));
  end;
{$endif}


{ D is a reference with WeakAttribute: it takes S without counting it, and
  is registered under the object S belongs to. An interface that does not
  answer for its object (IObjectInstance) is stored unregistered. }
procedure WeakRefAssign(var D: pointer; S: pointer);
  var
    obj : TObject;
    e,
    block : PWeakRefEntry;
    tables,
    oldtables : PPWeakRefEntry;
    tablebuckets,
    oldbuckets,
    wantbuckets,
    i,h : PtrUInt;
    wantblock,
    done,
    nomemory : boolean;
  begin
    obj:=nil;
    if assigned(S) and
       (IUnknown(S).QueryInterface(IObjectInstance,obj)<>S_OK) then
      obj:=nil;
    if (obj=nil) and (WeakRefCount=0) then
      begin
        D:=S;
        exit;
      end;
    block:=nil;
    tables:=nil;
    tablebuckets:=0;
    nomemory:=false;
    repeat
      oldtables:=nil;
      oldbuckets:=0;
      wantbuckets:=0;
      wantblock:=false;
      done:=false;
      WeakRefAcquire;
      if obj<>nil then
        begin
          { take in what was fetched outside the lock }
          if block<>nil then
            begin
              for i:=0 to WeakRefBlockEntries-1 do
                begin
                  block[i].NextOfRef:=WeakRefUnused;
                  WeakRefUnused:=@block[i];
                end;
              block:=nil;
            end;
          if (tables<>nil) and (tablebuckets>WeakRefBuckets) then
            begin
              oldtables:=WeakRefByRef;
              oldbuckets:=WeakRefBuckets;
              WeakRefUseTables(tables,tablebuckets);
              tables:=nil;
            end;
          { what is missing still? Longer chains will do when no larger
            tables can be had, no tables at all will not }
          if WeakRefUnused=nil then
            wantblock:=true;
          if (WeakRefCount>=WeakRefBuckets) and
             (WeakRefBuckets<WeakRefMaxBuckets) and
             not(nomemory and (WeakRefBuckets<>0)) then
            begin
              if WeakRefBuckets=0 then
                wantbuckets:=WeakRefFirstBuckets
              else
                wantbuckets:=WeakRefBuckets*2;
            end;
        end;
      if nomemory and (wantblock or (wantbuckets<>0)) then
        begin
          { nothing to register it with: it is left nil }
          WeakRefForget(@D);
          D:=nil;
          done:=true;
        end
      else if not wantblock and (wantbuckets=0) then
        begin
          nomemory:=false;
          { whatever D holds: it may have been overwritten behind our back }
          WeakRefForget(@D);
          D:=S;
          if obj<>nil then
            begin
              e:=WeakRefUnused;
              WeakRefUnused:=e^.NextOfRef;
              e^.Ref:=@D;
              e^.Obj:=pointer(obj);
              h:=WeakRefHash(e^.Ref,WeakRefBuckets);
              e^.NextOfRef:=WeakRefByRef[h];
              WeakRefByRef[h]:=e;
              h:=WeakRefHash(e^.Obj,WeakRefBuckets);
              e^.NextOfObj:=WeakRefByObj[h];
              WeakRefByObj[h]:=e;
              inc(WeakRefCount);
              WeakRefObjectGone:=@WeakRefObjectDestroyed;
{$if defined(FPC_HAS_FEATURE_RTTI) and defined(FPC_HAS_FEATURE_DYNARRAYS)}
              WeakRefMustCopyElements:=@WeakRefElementsMustCopy;
{$endif}
            end;
          done:=true;
        end;
      WeakRefRelease;
      { memory is given back and asked for without the lock }
      if oldtables<>nil then
        WeakRefDealloc(oldtables,2*oldbuckets*sizeof(pointer));
      if not done then
        begin
          if tables<>nil then
            begin
              { another thread has made them long enough meanwhile }
              WeakRefDealloc(tables,2*tablebuckets*sizeof(pointer));
              tables:=nil;
            end;
          if wantbuckets<>0 then
            begin
              tables:=WeakRefAlloc(2*wantbuckets*sizeof(pointer));
              if tables=nil then
                nomemory:=true
              else
                begin
                  FillChar(tables^,2*wantbuckets*sizeof(pointer),0);
                  tablebuckets:=wantbuckets;
                end;
            end;
          if wantblock then
            begin
              block:=WeakRefAlloc(WeakRefBlockEntries*sizeof(TWeakRefEntry));
              if block=nil then
                nomemory:=true;
            end;
        end;
    until done;
    if tables<>nil then
      WeakRefDealloc(tables,2*tablebuckets*sizeof(pointer));
    if block<>nil then
      WeakRefDealloc(block,WeakRefBlockEntries*sizeof(TWeakRefEntry));
    if nomemory then
      HandleError(203);
  end;


procedure fpc_weak_intf_assign(var D: pointer; const S: pointer);[public,alias: 'FPC_WEAK_INTF_ASSIGN']; compilerproc;
  begin
    WeakRefAssign(D,S);
  end;


{ Finalize(D, Count) of one such reference }
procedure fpc_weak_intf_finalize(var D: pointer; Count: SizeInt);[public,alias: 'FPC_WEAK_INTF_FINALIZE']; compilerproc;
  begin
    if Count>0 then
      WeakRefAssign(D,nil);
  end;


class operator TWeakInterfaceRef.Initialize(var aRef: TWeakInterfaceRef);
  begin
    { the storage may hold anything: nothing is registered for it }
    aRef.Ref:=nil;
  end;


class operator TWeakInterfaceRef.Finalize(var aRef: TWeakInterfaceRef);
  begin
    { also for a nil one: its entry is still there if it was zeroed by a
      plain store }
    WeakRefAssign(aRef.Ref,nil);
  end;


class operator TWeakInterfaceRef.AddRef(var aRef: TWeakInterfaceRef);
  begin
    { the bytes of a reference registered elsewhere were copied here: this
      copy names the same object and is registered at its own address }
    if assigned(aRef.Ref) then
      WeakRefAssign(aRef.Ref,aRef.Ref);
  end;


class operator TWeakInterfaceRef.Copy(constref aSrc: TWeakInterfaceRef; var aDst: TWeakInterfaceRef);
  begin
    WeakRefAssign(aDst.Ref,aSrc.Ref);
  end;


class procedure TWeakInterfaceRef.Assign(var aField: Pointer; aValue: Pointer);
  begin
    WeakRefAssign(aField,aValue);
  end;


class function TWeakInterfaceRef.IsFieldOf(aInstance: TObject; aOffset: PtrUInt): Boolean;
  var
    vmt : PVmt;
    table : pointer;
    info,
    weakinfo : PRecordInfoInit;
    element : PRecordElement;
    i : longint;
  begin
    result:=false;
{$ifdef FPC_HAS_FEATURE_RTTI}
    if aInstance=nil then
      exit;
    weakinfo:=RTTIRecordInfoInit(TypeInfo(TWeakInterfaceRef));
    vmt:=PVmt(aInstance.ClassType);
    while vmt<>nil do
      begin
        table:=vmt^.vInitTable;
        if assigned(table) then
          begin
            { as TObject.CleanupInstance reads it }
            info:=aligntoqword(table+2+PByte(table)[1]);
            element:=AlignTypeData(Pointer(@info^.Count)+SizeOf(info^.Count));
            for i:=info^.Count downto 1 do
              begin
                if (element^.Offset=aOffset) and
                   (PTypeKind(element^.TypeInfo^)^=tkRecord) and
                   (RTTIRecordInfoInit(element^.TypeInfo^)=weakinfo) then
                  begin
                    result:=true;
                    exit;
                  end;
                inc(element);
              end;
          end;
        vmt:=vmt^.vParent;
      end;
{$endif FPC_HAS_FEATURE_RTTI}
  end;


class function TWeakInterfaceRef.OccursIn(aTypeInfo: Pointer): Boolean;
  begin
{$if defined(FPC_HAS_FEATURE_RTTI) and defined(FPC_HAS_FEATURE_DYNARRAYS)}
    result:=assigned(aTypeInfo) and
      (PTypeKind(aTypeInfo)^ in [tkRecord,tkObject,tkArray]) and
      WeakRefInStorage(aTypeInfo,RTTIRecordInfoInit(TypeInfo(TWeakInterfaceRef)));
{$else}
    result:=false;
{$endif}
  end;


class function TWeakInterfaceRef.IsFieldOfRecord(aTypeInfo: Pointer; aOffset: PtrUInt): Boolean;
  var
    info,
    weakinfo : PRecordInfoInit;
    element : PRecordElement;
    i : longint;
  begin
    result:=false;
{$ifdef FPC_HAS_FEATURE_RTTI}
    if not assigned(aTypeInfo) or
       not(PTypeKind(aTypeInfo)^ in [tkRecord,tkObject]) then
      exit;
    weakinfo:=RTTIRecordInfoInit(TypeInfo(TWeakInterfaceRef));
    info:=RTTIRecordInfoInit(aTypeInfo);
    element:=AlignTypeData(Pointer(@info^.Count)+SizeOf(info^.Count));
    for i:=info^.Count downto 1 do
      begin
        if (element^.Offset=aOffset) and
           (PTypeKind(element^.TypeInfo^)^=tkRecord) and
           (RTTIRecordInfoInit(element^.TypeInfo^)=weakinfo) then
          begin
            result:=true;
            exit;
          end;
        inc(element);
      end;
{$endif FPC_HAS_FEATURE_RTTI}
  end;

{$endif FPC_HAS_FEATURE_CLASSES}
