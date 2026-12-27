{ tests delphi compatible implementation of interfaces by delegation to
  class-type properties: the implementing class gets its own interface vtable,
  calls through it are forwarded to the object currently returned by the
  property, methods are searched in the class of the property first and
  method resolution clauses are allowed }
{$ifdef fpc}
{$mode objfpc}
{$endif fpc}

type
  IFoo = interface
    ['{9D3E2C61-7C4B-4D2A-9E55-3A1F3B1C8A01}']
    function Foo : longint;
    function Bar : longint;
  end;

  TFooImpl = class(TObject,IFoo)
  protected
    { all methods are protected, they must be used nevertheless }
    function QueryInterface({$IFDEF FPC_HAS_CONSTREF}constref{$ELSE}const{$ENDIF} iid : tguid;out obj) : longint;{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    function _AddRef : longint;{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    function _Release : longint;{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
    function Foo : longint;
    function Bar : longint;
  public
    refs : longint;
    val : longint;
    constructor Create(aval : longint);
  end;

  TOuterBase = class(TObject)
  public
    fimpl : TFooImpl;
    function GetImplStatic : TFooImpl;
    function GetImplVirtual : TFooImpl; virtual;
    function MyBar : longint;
  end;

  TOuterField = class(TOuterBase,IFoo)
    function IFoo.Bar = MyBar;
    property Impl : TFooImpl read fimpl implements IFoo;
  end;

  TOuterStatic = class(TOuterBase,IFoo)
    function IFoo.Bar = MyBar;
    property Impl : TFooImpl read GetImplStatic implements IFoo;
  end;

  TOuterVirtual = class(TOuterBase,IFoo)
    function IFoo.Bar = MyBar;
    property Impl : TFooImpl read GetImplVirtual implements IFoo;
  end;

  { without method resolution clause, everything is implemented by the delegate }
  TOuterPlain = class(TOuterBase,IFoo)
    property Impl : TFooImpl read fimpl implements IFoo;
  end;

  TOuterIntf = class(TObject,IFoo)
    fintf : IFoo;
    property Intf : IFoo read fintf implements IFoo;
  end;

  { the class of the delegate delegates the interface as well }
  TNestedClass = class(TObject,IFoo)
    fouter : TOuterField;
    property Outer : TOuterField read fouter implements IFoo;
  end;

  TNestedIntf = class(TObject,IFoo)
    fouter : TOuterIntf;
    function GetOuter : TOuterIntf;
    property Outer : TOuterIntf read GetOuter implements IFoo;
  end;

  { the method resolution clause applies only to the interface of
    TResolvedImpl itself }
  TResolvedImpl = class(TInterfacedObject,IFoo)
    function Foo : longint;
    function Bar : longint;
    function MyFoo : longint;
    function IFoo.Foo = MyFoo;
  end;

  TOuterResolved = class(TObject,IFoo)
    fimpl : TResolvedImpl;
    property Impl : TResolvedImpl read fimpl implements IFoo;
  end;


constructor TFooImpl.Create(aval : longint);
  begin
    inherited Create;
    val:=aval;
  end;


function TFooImpl.QueryInterface({$IFDEF FPC_HAS_CONSTREF}constref{$ELSE}const{$ENDIF} iid : tguid;out obj) : longint;{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
  begin
    if GetInterface(iid,obj) then
      result:=0
    else
      result:=longint($80004002);
  end;


function TFooImpl._AddRef : longint;{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
  begin
    inc(refs);
    result:=refs;
  end;


function TFooImpl._Release : longint;{$IFNDEF WINDOWS}cdecl{$ELSE}stdcall{$ENDIF};
  begin
    dec(refs);
    result:=refs;
  end;


function TFooImpl.Foo : longint;
  begin
    result:=val;
  end;


function TFooImpl.Bar : longint;
  begin
    result:=val+1;
  end;


function TOuterBase.GetImplStatic : TFooImpl;
  begin
    result:=fimpl;
  end;


function TOuterBase.GetImplVirtual : TFooImpl;
  begin
    result:=fimpl;
  end;


function TOuterBase.MyBar : longint;
  begin
    result:=3;
  end;


function TNestedIntf.GetOuter : TOuterIntf;
  begin
    result:=fouter;
  end;


function TResolvedImpl.Foo : longint;
  begin
    result:=1;
  end;


function TResolvedImpl.Bar : longint;
  begin
    result:=3;
  end;


function TResolvedImpl.MyFoo : longint;
  begin
    result:=2;
  end;


function InInstance(p : pointer; o : TObject) : boolean;
  begin
    result:=(PByte(p)>=PByte(o)) and (PByte(p)<PByte(o)+o.InstanceSize);
  end;


{ the temp. interface used by as is released at the end of the routine }
function AsFoo(o : TObject) : pointer;
  var
    i : IFoo;
  begin
    i:=o as IFoo;
    result:=pointer(i);
  end;


procedure Test(o : TOuterBase; const i1 : IFoo; expectedbar,code : longint);
  var
    d1,d2 : TFooImpl;
    i2,i3 : IFoo;
  begin
    d1:=TFooImpl.Create(1);
    d2:=TFooImpl.Create(10);
    o.fimpl:=d1;
    if not o.GetInterface(IFoo,i2) then
      halt(code+12);
    { the interface is implemented by o itself }
    if not InInstance(pointer(i2),o) then
      halt(code+1);
    { i1 has been obtained by an implicit conversion while o.fimpl was nil }
    if (pointer(i1)<>pointer(i2)) or (AsFoo(o)<>pointer(i2)) then
      halt(code+2);
    { reference counting is done by the delegate }
    if d1.refs<>1 then
      halt(code+3);
    if i2.Foo<>1 then
      halt(code+4);
    if i2.Bar<>expectedbar then
      halt(code+5);
    { QueryInterface of the delegate returns the interface of the delegate }
    if i2.QueryInterface(IFoo,i3)<>0 then
      halt(code+6);
    if not InInstance(pointer(i3),d1) then
      halt(code+7);
    if d1.refs<>2 then
      halt(code+8);
    i3:=nil;
    { the delegate is fetched on each call }
    o.fimpl:=d2;
    if i2.Foo<>10 then
      halt(code+9);
    o.fimpl:=d1;
    i2:=nil;
    if d1.refs<>0 then
      halt(code+10);
    if d2.refs<>0 then
      halt(code+11);
    o.free;
    d1.free;
    d2.free;
  end;


procedure TestNested;
  var
    impl : TFooImpl;
    oi : TOuterIntf;
    ofield : TOuterField;
    nc : TNestedClass;
    ni : TNestedIntf;
    i : IFoo;
  begin
    impl:=TFooImpl.Create(1);

    ofield:=TOuterField.Create;
    ofield.fimpl:=impl;
    nc:=TNestedClass.Create;
    nc.fouter:=ofield;
    i:=nc;
    if not InInstance(pointer(i),nc) then
      halt(50);
    if (impl.refs<>1) or (i.Foo<>1) then
      halt(51);
    i:=nil;
    if impl.refs<>0 then
      halt(52);
    nc.free;
    ofield.free;

    oi:=TOuterIntf.Create;
    oi.fintf:=impl;
    ni:=TNestedIntf.Create;
    ni.fouter:=oi;
    i:=ni;
    if not InInstance(pointer(i),ni) then
      halt(53);
    if (impl.refs<>2) or (i.Foo<>1) or (i.Bar<>2) then
      halt(54);
    i:=nil;
    if impl.refs<>1 then
      halt(55);
    ni.free;
    oi.free;
    if impl.refs<>0 then
      halt(56);
    impl.free;
  end;


{ a method resolution clause in the class of the delegate is not used when the
  interface is obtained from the delegating object }
procedure TestResolved;
  var
    o : TOuterResolved;
    i1,i2 : IFoo;
  begin
    o:=TOuterResolved.Create;
    o.fimpl:=TResolvedImpl.Create;
    i1:=o;
    if i1.Foo<>1 then
      halt(60);
    if i1.Bar<>3 then
      halt(61);
    i2:=o.fimpl;
    if i2.Foo<>2 then
      halt(62);
    i2:=nil;
    { frees o.fimpl }
    i1:=nil;
    o.free;
  end;


var
  of_ : TOuterField;
  os : TOuterStatic;
  ov : TOuterVirtual;
  op : TOuterPlain;
begin
  { the implicit conversions to the const parameter neither call the getter
    nor do any reference counting, so they work with o.fimpl=nil }
  of_:=TOuterField.Create;
  Test(of_,of_,3,10);
  os:=TOuterStatic.Create;
  Test(os,os,3,20);
  ov:=TOuterVirtual.Create;
  Test(ov,ov,3,30);
  op:=TOuterPlain.Create;
  Test(op,op,2,40);
  TestNested;
  TestResolved;
  writeln('ok');
end.
