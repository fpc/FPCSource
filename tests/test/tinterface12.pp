{ Delphi: an explicit cast of a COM interface to a class returns the object that
  implements the interface, or nil if the object is not of this class }
program tinterface12;

{$mode delphi}
{$objectchecks off}

uses
  SysUtils;

type
  ITest = interface
    ['{5D0C6A51-2C34-4E3E-8D3A-5B7B0E1F2A01}']
  end;

  TParent = class(TInterfacedObject, ITest)
  end;

  TChild = class(TParent)
  end;

  TDelegate = class(TInterfacedObject, ITest)
    FTest: ITest;
    property Test: ITest read FTest implements ITest;
  end;

  TGeneric<T: class> = class
    class function Cast(const Intf: ITest): T;
  end;

class function TGeneric<T>.Cast(const Intf: ITest): T;
begin
  Result := T(Intf);
end;

{ with object checks, the cast is the same as "as" }
{$objectchecks on}
function CheckedCast(const Intf: ITest): Boolean;
var
  Obj: TObject;
begin
  Result := False;
  if TParent(Intf) = (Intf as TParent) then
    try
      Obj := TDelegate(Intf);
    except
      on EInvalidCast do
        Result := True;
    end;
end;
{$objectchecks off}

function GetTest(Obj: TParent): ITest;
begin
  Result := Obj;
end;

procedure Check(Ok: Boolean; Code: LongInt);
begin
  if not Ok then
    begin
      WriteLn('Error at ', Code);
      Halt(Code);
    end;
end;

procedure Run;
var
  Obj: TChild;
  Delegate: TDelegate;
  Intf: ITest;
  Unk: IUnknown;
begin
  Check(TObject(Unk) = nil, 1);
  Obj := TChild.Create;
  Intf := Obj;
  Check(TParent(Intf) = Obj, 2);
  Check(TDelegate(Intf) = nil, 3);
  Check(TObject(GetTest(Obj)) = Obj, 4);
  Check(TGeneric<TParent>.Cast(Intf) = Obj, 5);
  Check(CheckedCast(Intf), 6);
  Delegate := TDelegate.Create;
  Delegate.FTest := Intf;
  Unk := Delegate;
  Check(TObject(Unk) = Delegate, 7);
  Intf := Delegate;
  Check(TObject(Intf) = Obj, 8);
end;

begin
  Run;
end.
