{$mode objfpc}
{$modeswitch prefixedattributes}
{$modeswitch advancedrecords}
{$ASSERTIONS ON}

unit gvectortest;

interface

uses fpcunit, testregistry, gvector;

type vectorlli=specialize TVector<longint>;
     rec=record
      a,b:longint;
     end;
     vectorrec=specialize TVector<rec>;
     vectorintf=specialize TVector<IInterface>;
     weakrec=record
     public
      [Weak] r:IInterface;
      tag:longint;
      held:IInterface;
     end;
     vectorweak=specialize TVector<weakrec>;

type TGVectorTest = class(TTestCase)
  Published
    procedure PushBackTest;
    procedure ResizeTest;
    procedure PopbackTest;
    procedure InsertEraseTest;
    procedure MutableTest;
    procedure EraseManagedTest;
    procedure WeakInsertTest;
    procedure WeakInsertGrowTest;
    procedure WeakEraseTest;
  public
    procedure Setup;override;
  private
    data:vectorlli;
  end;

implementation

procedure TGVectorTest.PushBackTest;
var i:longint;
begin
  AssertEquals('Not IsEmpty', true, data.IsEmpty);
  for i:=0 to 10 do
    data.pushBack(i);
  for i:=0 to 10 do
    AssertEquals('Wrong data', i, data[i]);

  writeln(data[11]);

  AssertEquals('Wrong size', 11, data.size);
  AssertEquals('IsEmpty', false, data.IsEmpty);
end;

procedure TGVectorTest.ResizeTest;
var i:longint;
begin
  AssertEquals('Not IsEmpty', true, data.IsEmpty);
  data.resize(50);
  AssertEquals('IsEmpty', false, data.IsEmpty);
  for i:=0 to 49 do
    data[i]:=3*i;
  for i:=0 to 49 do
    AssertEquals('Wrong data', 3*i, data[i]);
  AssertEquals('Wrong size', 50, data.size);
end;

procedure TGVectorTest.PopbackTest;
var i:longint;
begin
  for i:=0 to 49 do begin
    data.pushBack(5*i);
    AssertEquals('Wrong end', 5*i, data.back);
    AssertEquals('Wrong front', 0, data.front);
  end;
  for i:=1 to 10 do begin
    data.popBack;
    AssertEquals('Wrong end after popback', 5*(49-i), data.back);
  end;
end;

procedure TGVectorTest.InsertEraseTest;
var i:longint;
begin
  for i:=0 to 9 do
    data.pushBack(i);
  data.insert(3,100);
  for i:=0 to 2 do
    AssertEquals('Wrong data before insert', i, data[i]);
  AssertEquals('Wrong data', 100, data[3]);
  for i:=4 to 10 do
    AssertEquals('Wrong data after insert', i-1, data[i]);
  data.erase(4);
  for i:=4 to 9 do
    AssertEquals('Wrong data after erase', i, data[i]);
  AssertEquals('Wrong data before erase', 100, data[3]);
  for i:=0 to 2 do
    AssertEquals('Wrong data before erase', i, data[i]);
end;

procedure TGVectorTest.MutableTest;
var dat:vectorrec;
begin
  dat:=vectorrec.create;
  dat.resize(2);
  dat.mutable[0]^.a:=5;
  dat.mutable[0]^.b:=7;
  AssertEquals('Wrong data', 5, dat[0].a);
  AssertEquals('Wrong data', 7, dat[0].b);
  dat.mutable[0]^.a:=45;
  dat.mutable[0]^.b:=47;
  AssertEquals('Wrong data', 45, dat[0].a);
  AssertEquals('Wrong data', 47, dat[0].b);
end;

type
  { counts its references and frees nothing when the count reaches 0, so a
    count that goes wrong is read rather than freeing memory still in use }
  TCounted = class(TObject, IInterface)
    count: longint;
    function QueryInterface({$IFDEF FPC_HAS_CONSTREF}constref{$ELSE}const{$ENDIF} iid: tguid; out obj): longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    function _AddRef: longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    function _Release: longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
  end;

function TCounted.QueryInterface({$IFDEF FPC_HAS_CONSTREF}constref{$ELSE}const{$ENDIF} iid: tguid; out obj): longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
begin
  pointer(obj):=nil;
  result:=longint($80004002);
end;

function TCounted._AddRef: longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
begin
  inc(count);
  result:=count;
end;

function TCounted._Release: longint; {$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
begin
  dec(count);
  result:=count;
end;

procedure TGVectorTest.EraseManagedTest;
var intfs:vectorintf;
    a,b,c:TCounted;

  { the reference converted for the call is released when this returns }
  procedure push(o:TCounted);
  begin
    intfs.pushBack(o);
  end;

begin
  a:=TCounted.create;
  b:=TCounted.create;
  c:=TCounted.create;
  intfs:=vectorintf.create;
  push(a);
  push(b);
  intfs.erase(0);
  AssertEquals('Wrong count of erased item', 0, a.count);
  AssertEquals('Wrong count after erase', 1, b.count);
  push(c);
  AssertEquals('Wrong count after push back', 1, b.count);
  AssertEquals('Wrong count of pushed item', 1, c.count);
  intfs.free;
  AssertEquals('Wrong count after free', 0, b.count);
  AssertEquals('Wrong count of pushed item after free', 0, c.count);
  a.free;
  b.free;
  c.free;
end;

{ adds an item naming aObj; the local record is finalized when this returns }
procedure pushWeak(aVector:vectorweak; const aObj:IInterface; aTag:longint);
var r:weakrec;
begin
  r.r:=aObj;
  r.tag:=aTag;
  aVector.pushBack(r);
end;

procedure insertWeak(aVector:vectorweak; aPosition:SizeUInt; const aObj:IInterface; aTag:longint);
var r:weakrec;
begin
  r.r:=aObj;
  r.tag:=aTag;
  aVector.insert(aPosition,r);
end;

{ the tags and the weak references of aVector's items: 'n' for one reading nil }
function weakItems(aVector:vectorweak):string;
var i:SizeUInt;
begin
  result:='';
  i:=0;
  while i<aVector.size do
  begin
    if aVector.mutable[i]^.r=nil then
      result:=result+'n'
    else
      result:=result+chr(ord('0')+aVector.mutable[i]^.tag);
    inc(i);
  end;
end;

procedure TGVectorTest.WeakInsertTest;
var weaks:vectorweak;
    objs:array[0..5] of IInterface;
    i:longint;
begin
  for i:=0 to 5 do
    objs[i]:=TInterfacedObject.create;
  weaks:=vectorweak.create;
  for i:=0 to 2 do
    pushWeak(weaks,objs[i],i);
  { into a vector with room: no growth }
  insertWeak(weaks,1,objs[3],3);
  AssertEquals('Wrong items after insert', '0312', weakItems(weaks));
  objs[1]:=nil;
  AssertEquals('Wrong items after destroying an object', '03n2', weakItems(weaks));
  objs[2]:=nil;
  AssertEquals('Wrong items after destroying an object', '03nn', weakItems(weaks));
  objs[3]:=nil;
  AssertEquals('Wrong items after destroying an object', '0nnn', weakItems(weaks));
  weaks.free;
  { into an empty vector, then appended at the end }
  weaks:=vectorweak.create;
  insertWeak(weaks,0,objs[4],4);
  insertWeak(weaks,1,objs[5],5);
  AssertEquals('Wrong items after insert', '45', weakItems(weaks));
  objs[4]:=nil;
  AssertEquals('Wrong items after destroying an object', 'n5', weakItems(weaks));
  weaks.free;
  objs[0]:=nil;
  objs[5]:=nil;
end;

procedure TGVectorTest.WeakInsertGrowTest;
var weaks:vectorweak;
    objs:array[0..4] of IInterface;
    i:longint;
begin
  for i:=0 to 4 do
    objs[i]:=TInterfacedObject.create;
  weaks:=vectorweak.create;
  { four items fill the first capacity, so the insert grows the vector }
  for i:=0 to 3 do
    pushWeak(weaks,objs[i],i);
  insertWeak(weaks,0,objs[4],4);
  AssertEquals('Wrong items after insert', '40123', weakItems(weaks));
  objs[2]:=nil;
  AssertEquals('Wrong items after destroying an object', '401n3', weakItems(weaks));
  objs[4]:=nil;
  AssertEquals('Wrong items after destroying an object', 'n01n3', weakItems(weaks));
  weaks.free;
  objs[0]:=nil;
  objs[1]:=nil;
  objs[3]:=nil;
end;

procedure TGVectorTest.WeakEraseTest;
var weaks:vectorweak;
    objs:array[0..2] of IInterface;
    held:TCounted;
    heldref:IInterface;
    i:longint;
begin
  for i:=0 to 2 do
    objs[i]:=TInterfacedObject.create;
  { every item also holds a counted reference, so that the slot an erase
    vacates is seen to be emptied }
  held:=TCounted.create;
  heldref:=held;
  weaks:=vectorweak.create;
  for i:=0 to 2 do
  begin
    pushWeak(weaks,objs[i],i);
    weaks.mutable[i]^.held:=heldref;
  end;
  heldref:=nil;
  AssertEquals('Wrong count after push back', 3, held.count);
  weaks.erase(0);
  AssertEquals('Wrong items after erase', '12', weakItems(weaks));
  AssertEquals('Wrong count after erase', 2, held.count);
  objs[1]:=nil;
  AssertEquals('Wrong items after destroying an object', 'n2', weakItems(weaks));
  { the last item, then the only one }
  weaks.erase(1);
  AssertEquals('Wrong items after erasing the last item', 'n', weakItems(weaks));
  AssertEquals('Wrong count after erasing the last item', 1, held.count);
  objs[2]:=nil;
  AssertEquals('Wrong items after destroying an erased item''s object', 'n', weakItems(weaks));
  weaks.erase(0);
  AssertEquals('Wrong size after erasing the only item', 0, weaks.size);
  AssertEquals('Wrong count after erasing the only item', 0, held.count);
  weaks.free;
  objs[0]:=nil;
  held.free;
end;

procedure TGVectorTest.Setup;
begin
  data:=vectorlli.create;
end;

initialization
  RegisterTest(TGVectorTest);
end.
