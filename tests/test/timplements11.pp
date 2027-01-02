{ %FAIL }
{ %EXPECTMSGS=2003 }

{ only a property of a class can implement an interface, not one of an interface }
program timplements11;

{$mode objfpc}

type
  ITest = interface
  end;
  ISecond = interface
    function GetValue: ITest;
    property Value: ITest read GetValue implements ITest;
  end;

begin
end.
