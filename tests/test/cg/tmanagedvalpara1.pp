{ Value parameters of managed types too large for a register, given values that
  belong to the caller's temporaries or that another argument changes: what such
  a value refers to has to stay alive until the routine counts its reference. }

{$mode objfpc}{$h+}
{$modeswitch statementexpressions}
{$modeswitch advancedrecords}

uses
  SysUtils;

type
  TRecS = record
    s: ansistring;
    a, b, c: int64;
  end;

  TOuter = record
    n: int64;
    r: TRecS;
  end;

  TArrS = array[0..2] of ansistring;

  TRecI = record
    i: IInterface;
    a, b, c: int64;
  end;

  { counts the calls to its operators }
  TRecM = record
    n, a, b, c: int64;
    class operator Initialize(var x: TRecM);
    class operator Finalize(var x: TRecM);
    class operator AddRef(var x: TRecM);
    class operator Copy(constref x: TRecM; var y: TRecM);
  end;

  { a handle: Initialize makes one with one reference, AddRef and Finalize
    count them; there is no Copy operator }
  TRecH = record
    h, a, b, c: int64;
    class operator Initialize(var x: TRecH);
    class operator Finalize(var x: TRecH);
    class operator AddRef(var x: TRecH);
  end;

  { a record with a constructor }
  TRecC = record
    s: ansistring;
    a, b, c: int64;
    constructor Init(const v: ansistring);
  end;

  TTakeS = procedure(r: TRecS);
  TArrR = array of TRecS;
  PRecS = ^TRecS;
  { a pointer cast to it reads the memory the pointer points to }
  TView = array[0..0] of TRecS;

  TNumbered = class(TInterfacedObject)
    nr: longint;
    destructor Destroy; override;
  end;

  {$packenum 1}
  TKind = (kA, kB, kC, kD);
  {$packenum default}
  TKindPart = kA..kC;

  { an object with a managed field, passed by value }
  TItem = object
    Count: longint;
    List: array of longint;
    procedure AssignFrom(L: TItem);
  end;

  { static arrays whose index is narrower than an address, and one whose
    index does not fit 32 bits }
  TItems = class
    ByKind: array[TKindPart] of TItem;
    BySigned: array[-2..1] of TItem;
{$ifdef cpu64}
    ByWide: array[$100000000..$100000002] of TItem;
{$endif}
  end;

var
  Failed: boolean = false;
  Alive: array[0..9] of boolean;
  Initialized, Finalized, Referenced, Copied: longint;
  x: TRecS;
  y: TRecI;
  items: TArrR;
  held: PRecS;
  lastwhat: string;
  blocks: array[0..15] of pointer;
  HandleRefs: array[1..32] of longint;
  Handles, UnknownHandles, MisalignedHandles: longint;
  citems: array of TRecC;
  Seen: longint;

destructor TNumbered.Destroy;
begin
  Alive[nr]:=false;
  inherited;
end;

class operator TRecM.Initialize(var x: TRecM);
begin
  inc(Initialized);
  x.n:=0;
end;

class operator TRecM.Finalize(var x: TRecM);
begin
  inc(Finalized);
end;

class operator TRecM.AddRef(var x: TRecM);
begin
  inc(Referenced);
end;

class operator TRecM.Copy(constref x: TRecM; var y: TRecM);
begin
  inc(Copied);
  y.n:=x.n;
end;

class operator TRecH.Initialize(var x: TRecH);
begin
  inc(Handles);
  x.h:=Handles;
  HandleRefs[Handles]:=1;
end;

class operator TRecH.Finalize(var x: TRecH);
begin
  if (x.h>=1) and (x.h<=Handles) then
    dec(HandleRefs[x.h])
  else
    inc(UnknownHandles);
end;

class operator TRecH.AddRef(var x: TRecH);
begin
{$ifdef cpu64}
  { an AddRef operator may use atomic operations on its fields; a 32-bit target
    can align the stack to 4 bytes only (i386-win32) }
  if (ptruint(@x.h) and (sizeof(x.h)-1))<>0 then
    inc(MisalignedHandles);
{$endif}
  if (x.h>=1) and (x.h<=Handles) then
    inc(HandleRefs[x.h])
  else
    inc(UnknownHandles);
end;

procedure Fail(const what: string);
begin
  writeln(what);
  Failed:=true;
end;

function MakeR(n: longint): TRecS;
begin
  Result.s:='r'+IntToStr(n);
  Result.c:=n;
end;

function MakeInline(n: longint): TRecS; inline;
begin
  Result.s:='r'+IntToStr(n);
  Result.c:=n;
end;

function MakeOuter(n: longint): TOuter;
begin
  Result.r:=MakeR(n);
end;

function MakeA(n: longint): TArrS;
begin
  Result[1]:='a'+IntToStr(n);
end;

function MakeI(n: longint): TRecI;
var
  o: TNumbered;
begin
  o:=TNumbered.Create;
  o.nr:=n;
  Alive[n]:=true;
  Result.i:=o;
  Result.c:=n;
end;

function MakeM(n: longint): TRecM;
begin
  Result.n:=n;
end;

function MakeH: TRecH;
begin
  Result.a:=1;
end;

procedure TakeH(h1, h2: TRecH);
begin
end;

{ an element of a dynamic array beside a function result }
procedure HandleElement;
var
  hs: array of TRecH;
  i: longint;
begin
  setlength(hs,2);
  i:=paramcount+1;
  TakeH(hs[i],MakeH);
end;

{ the same with an index out of range: the routine is not called }
{$push}{$R+}
procedure HandleOutOfRange;
var
  hs: array of TRecH;
  i: longint;
begin
  setlength(hs,1);
  i:=paramcount+1;
  try
    TakeH(hs[i],MakeH);
    Fail('an index out of range: no error');
  except
    on ERangeError do
      ;
  end;
end;
{$pop}

procedure TItem.AssignFrom(L: TItem);
begin
  Count:=L.Count;
  if length(L.List)=1 then
    inc(Seen,L.List[0]);
end;

{ elements of static arrays given by value: the address kept for the copy
  holds an index that can be narrower than an address }
procedure NarrowIndices;
var
  a, b: TItems;
  k: TKind;
  j: longint;
{$ifdef cpu64}
  n: int64;
{$endif}
begin
  a:=TItems.Create;
  b:=TItems.Create;
  for k in TKindPart do
    begin
      b.ByKind[k].Count:=ord(k)+10;
      setlength(b.ByKind[k].List,1);
      b.ByKind[k].List[0]:=ord(k)+1;
    end;
  for j:=-2 to 1 do
    begin
      b.BySigned[j].Count:=j+20;
      setlength(b.BySigned[j].List,1);
      b.BySigned[j].List[0]:=j+100;
    end;

  { a byte enumeration }
  Seen:=0;
  for k in TKindPart do
    a.ByKind[k].AssignFrom(b.ByKind[k]);
  if Seen<>1+2+3 then
    Fail('a byte enumeration index: '+IntToStr(Seen));
  for k in TKindPart do
    if (a.ByKind[k].Count<>ord(k)+10) or (DynArrayRefCount(pointer(b.ByKind[k].List))<>1) then
      Fail('a byte enumeration index: element '+IntToStr(ord(k)));

  { a longint, negative too }
  Seen:=0;
  for j:=-2 to 1 do
    a.BySigned[j].AssignFrom(b.BySigned[j]);
  if Seen<>98+99+100+101 then
    Fail('a longint index: '+IntToStr(Seen));
  for j:=-2 to 1 do
    if (a.BySigned[j].Count<>j+20) or (DynArrayRefCount(pointer(b.BySigned[j].List))<>1) then
      Fail('a longint index: element '+IntToStr(j));

  { a constant index }
  Seen:=0;
  a.ByKind[kB].AssignFrom(b.ByKind[kB]);
  if Seen<>2 then
    Fail('a constant index: '+IntToStr(Seen));

{$ifdef cpu64}
  { an index that does not fit 32 bits }
  for n:=$100000000 to $100000002 do
    begin
      b.ByWide[n].Count:=n-$100000000+30;
      setlength(b.ByWide[n].List,1);
      b.ByWide[n].List[0]:=n-$100000000+1000;
    end;
  Seen:=0;
  for n:=$100000000 to $100000002 do
    a.ByWide[n].AssignFrom(b.ByWide[n]);
  if Seen<>1000+1001+1002 then
    Fail('an index that does not fit 32 bits: '+IntToStr(Seen));
  for n:=$100000000 to $100000002 do
    if (a.ByWide[n].Count<>n-$100000000+30) or (DynArrayRefCount(pointer(b.ByWide[n].List))<>1) then
      Fail('an index that does not fit 32 bits: element '+IntToStr(n));
{$endif}
  a.Free;
  b.Free;
end;

constructor TRecC.Init(const v: ansistring);
begin
  s:=v;
  a:=1;
end;

operator + (const x, y: TRecS): TRecS;
begin
  Result.s:=x.s+y.s;
  Result.c:=x.c+y.c;
end;

procedure Take(const what, s1, s2: string; r1, r2: TRecS);
begin
  if (r1.s<>s1) or (r2.s<>s2) then
    Fail(what+': got "'+r1.s+'" and "'+r2.s+'"');
  r1.s:='changed';
end;

procedure TakeConst(r1: TRecS; const c: TRecS; r2: TRecS);
begin
  if (r1.s<>'r1') or (c.s<>'r2') or (r2.s<>'r3') then
    Fail('with a const parameter: got "'+r1.s+'", "'+c.s+'" and "'+r2.s+'"');
end;

procedure TakeA(a1, a2: TArrS);
begin
  if (a1[1]<>'a1') or (a2[1]<>'a2') then
    Fail('two arrays: got "'+a1[1]+'" and "'+a2[1]+'"');
end;

procedure TakeI(const what: string; i1, i2: TRecI);
begin
  if not Alive[i1.c] or not Alive[i2.c] then
    Fail(what+': an object was freed');
end;

procedure TakeM(m: TRecM);
begin
  if m.n<>1 then
    Fail('a record with management operators');
end;

procedure TakeAndRaise(r: TRecS);
begin
  raise Exception.Create(r.s);
end;

procedure TakeX(r: TRecS);
begin
  if r.s<>'r7' then
    Fail('a variable the procedure expression changes: got "'+r.s+'"');
end;

function GetTakeX: TTakeS;
begin
  x:=MakeR(7);
  Result:=@TakeX;
end;

procedure FreeBlocks;
var
  i: longint;
begin
  for i:=low(blocks) to high(blocks) do
    begin
      freemem(blocks[i]);
      blocks[i]:=nil;
    end;
end;

{ uses memory just released again; the blocks of the previous call are freed
  first, so that the newest free memory is the one released }
procedure Refill;
var
  i, size: longint;
begin
  for size:=0 to 3 do
    for i:=0 to 3 do
      begin
        getmem(blocks[size*4+i],sizeof(TRecS)+size*8);
        fillchar(blocks[size*4+i]^,sizeof(TRecS)+size*8,0);
      end;
end;

procedure DropItems;
begin
  FreeBlocks;
  items:=nil;
  Refill;
end;

function DropAndGetTake: TTakeS;
begin
  DropItems;
  Result:=@TakeX;
end;

function DropAndGetOne: longint;
begin
  DropItems;
  Result:=1;
end;

function DropHeldAndGetOne: longint;
begin
  FreeBlocks;
  dispose(held);
  held:=nil;
  Refill;
  Result:=1;
end;

{ the address of r goes on the stack, so r is evaluated first }
procedure TakeLast(n1, n2, n3, n4, n5, n6, n7, n8: longint; r: TRecS);
begin
  if r.s<>'r7' then
    Fail(lastwhat+' that another argument releases: got "'+r.s+'"');
end;

procedure TakeLastC(n1, n2, n3, n4, n5, n6, n7, n8: longint; r: TRecC);
begin
  if r.s<>'c7' then
    Fail('a record constructor called on an element that another argument releases: got "'+r.s+'"');
end;

function DropCItemsAndGetOne: longint;
begin
  FreeBlocks;
  citems:=nil;
  Refill;
  Result:=1;
end;

function ChangeY: TRecI;
begin
  y:=MakeI(4);
  Result:=MakeI(5);
end;

procedure Results(yes: boolean);
var
  v: TRecS;
begin
  Take('two function results','r1','r2',MakeR(1),MakeR(2));
  Take('with an operator','r1r2','r3',MakeR(1)+MakeR(2),MakeR(3));
  Take('two inline functions','r1','r2',MakeInline(1),MakeInline(2));
  Take('a field of two results','r1','r2',MakeOuter(1).r,MakeOuter(2).r);
  Take('two if expressions','r1','r4',
    if yes then MakeR(1) else MakeR(2),
    if yes then MakeR(4) else MakeR(3));
  TakeConst(MakeR(1),MakeR(2),MakeR(3));
  TakeA(MakeA(1),MakeA(2));
  v:=MakeR(2);
  Take('a variable','r2','r1',v,MakeR(1));
  if (v.s<>'r2') or (StringRefCount(v.s)<>1) then
    Fail('the variable changed');
end;

procedure Managed;
begin
  TakeM(MakeM(1));
end;

procedure Raising;
begin
  try
    TakeAndRaise(MakeR(1));
    Fail('no exception');
  except
    on e: Exception do
      if e.message<>'r1' then
        Fail('the exception''s text: '+e.message);
  end;
end;

procedure Interfaces;
begin
  TakeI('two results with an interface',MakeI(1),MakeI(2));
end;

procedure TakeMI(m: TRecM; i: longint);
begin
end;

{ arithmetic in another argument runs no code that can release the record:
  the call counts its references as often as beside a plain read }
procedure Arithmetic;
var
  ms: array of TRecM;
  k, before, plain: longint;
begin
  setlength(ms,1);
  k:=paramcount+1;
  before:=Referenced;
  TakeMI(ms[0],k);
  plain:=Referenced-before;
  before:=Referenced;
  TakeMI(ms[0],k+1);
  if Referenced-before<>plain then
    Fail('arithmetic beside a record: '+IntToStr(Referenced-before)+' references, '+IntToStr(plain)+' beside a plain read');
  before:=Referenced;
  TakeMI(ms[0],ord(k>1));
  if Referenced-before<>plain then
    Fail('a comparison beside a record: '+IntToStr(Referenced-before)+' references, '+IntToStr(plain)+' beside a plain read');
end;

var
  i: longint;
  used: ptruint;
begin
  Results(true);

  { the temporary and the parameter are finalized, nothing is copied }
  Managed;
  if (Initialized<>1) or (Finalized<>2) or (Referenced<>1) or (Copied<>0) then
    begin
      writeln('operators: Initialize ',Initialized,', Finalize ',Finalized,', AddRef ',Referenced,', Copy ',Copied);
      Failed:=true;
    end;
  Arithmetic;

  { every reference a copy takes is released, and only once }
  HandleElement;
  HandleOutOfRange;
  for i:=1 to Handles do
    if HandleRefs[i]<>0 then
      Fail('a record without a Copy operator: handle '+IntToStr(i)+' has '+IntToStr(HandleRefs[i])+' references');
  if UnknownHandles<>0 then
    Fail('a record without a Copy operator: a handle that was never made');
  if MisalignedHandles<>0 then
    Fail('a record without a Copy operator: AddRef got a misaligned copy');
  NarrowIndices;

{$if defined(cpuaarch64) and not defined(android) and not defined(embedded)}
  { on other targets such a record can be copied to the stack before the rest is
    evaluated }
  x:=MakeR(6);
  GetTakeX()(x);
  setlength(items,1);
  items[0]:=x;
  DropAndGetTake()(items[0]);
  setlength(items,1);
  items[0]:=x;
  lastwhat:='an element of a dynamic array';
  TakeLast(DropAndGetOne,2,3,4,5,6,7,8,items[0]);
  new(held);
  held^:=x;
  lastwhat:='a pointer cast to an array';
  TakeLast(DropHeldAndGetOne,2,3,4,5,6,7,8,TView(held)[0]);
  setlength(citems,1);
  TakeLastC(DropCItemsAndGetOne,2,3,4,5,6,7,8,citems[0].Init('c'+IntToStr(7)));
  FreeBlocks;
{$endif}

  { the rows below call a freed object where they fail }
  if Failed then
    halt(1);
  Interfaces;
{$if defined(cpuaarch64) and not defined(android) and not defined(embedded)}
  y:=MakeI(3);
  TakeI('a variable the second argument changes',y,ChangeY);
  y:=MakeI(3);
  TakeI('a variable the first argument changes',ChangeY,y);
{$endif}

  used:=GetHeapStatus.TotalAllocated;
  for i:=1 to 100 do
    begin
      Results(true);
      Interfaces;
      Raising;
    end;
  if GetHeapStatus.TotalAllocated<>used then
    Fail('memory is lost');

  if Failed then
    halt(1);
  writeln('ok');
end.
