program tanonfunc30;

{$mode objfpc}
{$modeswitch anonymousfunctions}
{$modeswitch functionreferences}

{ test calling named function nested within an an anonymous method }

type
  TIntFunc = reference to function: Integer;
  TMethod = function: Integer of object;

  TTest = class
    Value: Integer;
    constructor Create(aValue: Integer);
    function ViaSelf: TIntFunc;
    function ViaMethod: TMethod;
  end;

function Foo: TIntFunc;
begin
  Result := function: Integer
  var x: Integer;

    procedure bar;
    begin
      Inc(x, 2);
    end;

  begin
    x := 1;
    bar;
    Result := x;
  end;
end;

{ below, the nested routines use what belongs to the routine around the anonymous
  function, after that routine has returned }

{ only the nested function uses the parameter }
function Parameter(n: Integer): TIntFunc;
begin
  Result := function: Integer
    function Nested: Integer;
    begin
      Result := n;
    end;
  begin
    Result := Nested();
  end;
end;

{ two levels of nested routines, all of them change the same variable }
function Variable(n: Integer): TIntFunc;
var
  Count: Integer;
begin
  Count := n;
  Result := function: Integer
    procedure Nested1;
      procedure Nested2;
      begin
        Inc(Count, 10);
      end;
    begin
      Nested2();
      Inc(Count, 100);
    end;
  begin
    Nested1();
    Inc(Count);
    Result := Count;
  end;
end;

{ an anonymous function inside the nested function of another one }
function TwoFunctions(n: Integer): TIntFunc;
begin
  Result := function: Integer
    var
      Own: Integer;
    function Nested: Integer;
    var
      f: TIntFunc;
    begin
      f := function: Integer begin Result := n * 10 + Own end;
      Result := f();
    end;
  begin
    Own := n + 1;
    Result := Nested();
  end;
end;

constructor TTest.Create(aValue: Integer);
begin
  Value := aValue;
end;

function TTest.ViaSelf: TIntFunc;
begin
  Result := function: Integer
    function Nested: Integer;
    begin
      Result := Value;
    end;
  begin
    Result := Nested();
  end;
end;

function TTest.ViaMethod: TMethod;
begin
  Result := function: Integer
    function Nested: Integer;
    begin
      Result := Value;
    end;
  begin
    Result := Nested();
  end;
end;

procedure Check(a, b: TIntFunc; aExpected, bExpected, Code: Integer);
begin
  if (a() <> aExpected) or (b() <> bExpected) then
    halt(Code);
end;

var
  t1, t2: TTest;
  m1, m2: TMethod;
begin
  if foo()() <> 3 then
    halt(1);
  Check(Parameter(7), Parameter(8), 7, 8, 2);
  Check(Variable(1000), Variable(2000), 1111, 2111, 3);
  Check(TwoFunctions(7), TwoFunctions(8), 78, 89, 4);
  t1 := TTest.Create(7);
  t2 := TTest.Create(8);
  Check(t1.ViaSelf(), t2.ViaSelf(), 7, 8, 5);
  m1 := t1.ViaMethod();
  m2 := t2.ViaMethod();
  if (m1() <> 7) or (m2() <> 8) then
    halt(6);
  t1.Free;
  t2.Free;
end.

