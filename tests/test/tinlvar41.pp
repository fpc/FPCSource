{ the address of a routine as the initial value of an inline variable: a routine that is not
  overloaded gives its type, for an overloaded one the variable's type selects the overload }
program tinlvar41;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TIntFunc = function(a: Integer): Integer;
  TStrFunc = function(const a: String): Integer;

  TObj = class
    function Single(a: Integer): Integer;
  end;

function Foo(a: Integer): Integer; overload; forward;

function Foo(const a: String): Integer; overload;
begin
  Result := 2;
end;

function Foo(a: Integer): Integer; overload;
begin
  Result := 1;
end;

function Bar(a: Integer): Integer; forward;

function Bar(a: Integer): Integer;
begin
  Result := a + 10;
end;

function TObj.Single(a: Integer): Integer;
begin
  Result := a + 20;
end;

procedure Test;
var
  O: TObj;
begin
  var p1 := @Bar;
  if p1(1) <> 11 then
    Halt(1);
  var p2: TIntFunc := @Foo;
  if p2(1) <> 1 then
    Halt(2);
  var p3: TStrFunc := @Foo;
  if p3('a') <> 2 then
    Halt(3);
  var p4 := TIntFunc(@Foo);
  if p4(1) <> 1 then
    Halt(4);
  O := TObj.Create;
  var p5 := @O.Single;
  if p5(1) <> 21 then
    Halt(5);
  O.Free;
end;

begin
  Test;
  Writeln('ok');
end.
