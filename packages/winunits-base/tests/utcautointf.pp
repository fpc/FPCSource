{ Lifetime of the objects of the classes that ComObj builds on a type library }
unit UTCAutoIntf;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Windows, ActiveX, ComObj, fpcunit, testregistry;

type

  { TTestAutoIntf }

  TTestAutoIntf = class(TTestCase)
  published
    // The object is freed with the last reference to it.
    procedure TestFreed;
    // The interface of the type library can be asked for and used.
    procedure TestDispatch;
  end;

implementation

type
  TAutoIntf = class(TAutoIntfObject)
  public
    destructor Destroy; override;
  end;

var
  Freed: Integer;

destructor TAutoIntf.Destroy;
begin
  Inc(Freed);
  inherited Destroy;
end;

// the type library of the OLE types, which every Windows has
function StdOle: ITypeLib;
begin
  OleCheck(LoadRegTypeLib(StringToGUID('{00020430-0000-0000-C000-000000000046}'),2,0,0,Result));
end;

procedure TTestAutoIntf.TestFreed;
var
  Ref: IUnknown;
begin
  Freed:=0;
  Ref:=TAutoIntf.Create(StdOle,IDispatch);
  AssertEquals('Referenced',0,Freed);
  Ref:=Nil;
  AssertEquals('Released',1,Freed);
end;

procedure TTestAutoIntf.TestDispatch;
var
  Ref: IUnknown;
  Disp: IDispatch;
  Count: LongInt;
begin
  Freed:=0;
  Ref:=TAutoIntf.Create(StdOle,IDispatch);
  // not with AS, which would keep a reference in a temp
  OleCheck(Ref.QueryInterface(IDispatch,Disp));
  Ref:=Nil;
  Count:=0;
  OleCheck(Disp.GetTypeInfoCount(Count));
  AssertEquals('Type informations',1,Count);
  AssertEquals('Referenced',0,Freed);
  Disp:=Nil;
  AssertEquals('Released',1,Freed);
end;

initialization
  RegisterTest(TTestAutoIntf);
end.
